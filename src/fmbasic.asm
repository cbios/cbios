; Music in BASIC for the FM chip, in the MSX-MUSIC ROM: CALL MUSIC, PLAY #2 and
; what belongs to them.
;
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

;   CALL MUSIC[(drums[,0[,channels]...])]   CALL VOICE([@n][,[@n]]...)
;   CALL PITCH(Hz)   CALL TEMPER(n)   CALL TRANSPOSE(cents)
;   CALL BGM(n)      CALL STOPM       CALL PLAY(n,variable)   CALL AUDREG(r,v)
;   PLAY [#n,]string[,string]...
;
; The forms, the errors and what the chip is told are as measured on the
; FS-A1WSX (zerobas, evidence/fmstmt_probe.out and fmsound_probe.out).
;
; CALL MUSIC takes RAM below HIMEM. The word of this ROM's page in SLTWRK holds
; its address with bit 0 set; INIOPL's work area there is at an even one. BASIC's
; PLAY comes in through H.PLAY from then on, and every string goes into a queue
; of its voice. The player, on H.TIMI, takes the notes out. The voices are in the
; order of PLAY #2's strings: FM, the drums, the PSG's three.

BIOS_GICINI:    equ     $0090
BIOS_BREAKX:    equ     $00B7
BIOS_ID1:       equ     $002B
BAS_NEWSTT:     equ     $4601           ; goes on with the statement at HL
BAS_PTRGET:     equ     $5EA4           ; the variable at HL: DE its place
BAS_FRESTR:     equ     $67D0           ; the string in DAC: HL its descriptor
B_KBUF:         equ     $F55E           ; BUF, for the time of a statement
B_MEMSIZ:       equ     $F672           ; the string space's end
B_STKTOP:       equ     $F674           ; and its start
T_CLEAR:        equ     $92             ; tokens
T_CALL:         equ     $CA
T_TIMES:        equ     $F3
T_INT:          equ     $1C             ; an integer follows
T_HEX:          equ     $0C             ; a hexadecimal one


; The work area. The player has it in IX.
FA_ON:          equ     0               ; not 0: music plays
FA_PEND:        equ     1               ; PLAYs that wait for this one's end
FA_LIVE:        equ     2               ; voices that have not ended
FA_BGM:         equ     3               ; 0: PLAY waits for its end
FA_COUNT:       equ     4               ; voices,
FA_FMS:         equ     5               ; FM ones of them,
FA_PSGA:        equ     6               ; the first PSG one
FA_DRUM:        equ     7               ; the drums if there are any, or $FF
FA_COUNTED:     equ     8               ; this PLAY is in FA_PEND
FA_50HZ:        equ     9
FA_TEMPER:      equ     10
FA_PITCH:       equ     11              ; in cents
FA_TRANS:       equ     12
FA_STRUCK:      equ     14              ; the chip's drum register
FA_ACCENT:      equ     15              ; the volume of a drum with `!`
FA_USER:        equ     16              ; voice 63, as VOICE COPY has it: UV_NAME and on
FA_CHANS:       equ     48              ; the chip's nine channels, CH_SIZE bytes each
FA_TIMI:        equ     93              ; H.TIMI comes here, H.PLAY at FA_PLAY
FA_PLAY:        equ     FA_TIMI + 12
FA_VOICES:      equ     FA_PLAY + 6

; A voice, in IY.
FV_CHAN:        equ     0               ; its first channel
FV_CHANS:       equ     1
FV_NOTE:        equ     2               ; 1 = O0C, 13 = O1C
FV_VOL:         equ     3               ; FM: attenuation by V; PSG: the volume
FV_ATVOL:       equ     4               ; and by @V
FV_LEN:         equ     7
FV_GATE:        equ     9               ; 0: the note sounds to its end
FV_ENDED:       equ     11
FV_GET:         equ     12              ; places in the queue
FV_PUT:         equ     13
FV_RING:        equ     14
FV_RSIZE:       equ     16
FV_KIND:        equ     17              ; 0 FM, 1 the drums, 2 PSG
FV_OCT:         equ     18
FV_L:           equ     19
FV_T:           equ     20
FV_Q:           equ     21
FV_REST:        equ     22              ; 64ths of a frame the lengths left
FV_SHIFT:       equ     23              ; the transposition of the channel at hand
FV_SIZE:        equ     25

; A channel of the chip.
CH_INST:        equ     0               ; register $30: the voice * 16, the volume
CH_SHIFT:       equ     1               ; the voice's transposition in cents
CH_KEY:         equ     3               ; register $20 without the key
CH_LOW:         equ     4               ; register $10
CH_SIZE:        equ     5

FA_SIZE:        equ     (FA_VOICES + 12 * FV_SIZE + 9 * 35 + 3 * 30 + 1) & $FFFE ; what HIMEM goes down by

; The 32 bytes of a voice, as the MSX Datapack has them: a name of 8 bytes, then
UV_TRANS:       equ     8               ; the transposition in cents, two bytes
UV_FEED:        equ     10              ; bits 3-1 the feedback
UV_WAVE:        equ     21              ; not used there: here bits 4 and 3 of register 3
UV_OP:          equ     16              ; the modulator: registers 0, 2, 4 and 6
UV_CAR:         equ     24              ; the carrier: 1, 3 (bits 7 and 6), 5 and 7
UV_SIZE:        equ     32
UV_BUF:         equ     B_KBUF

; A voice's string while PLAY reads it, in IX: 16 bytes in BUF.
FP_PTR:         equ     0
FP_LEFT:        equ     2
FP_DEPTH:       equ     3               ; strings X has left
FP_STACK:       equ     4
FP_DEEP:        equ     2
FP_GROUP:       equ     10              ; a length within braces, 0: outside
FP_TIE:         equ     12
FP_DONE:        equ     13
FP_SIZE:        equ     16
FP_BASE:        equ     B_KBUF
FP_NAME:        equ     B_KBUF + 12 * FP_SIZE
FP_NAMELEN:     equ     40
FP_TEXT:        equ     FP_NAME + FP_NAMELEN

; What a queue holds: a note (1-109, with bit 7 set tied to the one before), its
; length and its gate; or one of these.
FQ_END:         equ     0
FQ_REST:        equ     $70             ; the length
FQ_WAIT:        equ     $71             ; the length; the sound goes on
FQ_VOL:         equ     $72             ; the byte
FQ_ATVOL:       equ     $73             ; the byte
FQ_VOICE:       equ     $74             ; the number
FQ_REG:         equ     $75             ; the register, the value
FQ_SHAPE:       equ     $76             ; the PSG's envelope
FQ_PERIOD:      equ     $77             ; its period, two bytes
FQ_DRUM:        equ     $78             ; the drums, those with `!`, the length
FQ_ACCENT:      equ     $79             ; the byte
FQ_ROOM:        equ     5               ; the most a command puts in

; The shortest note is 1/64, on the turbo R 1/96.
        IF TURBO_R
FM_SHORTEST:    equ     96
        ELSE
FM_SHORTEST:    equ     64
        ENDIF

;--------------------------------
; IX = the work area. Syntax error if CALL MUSIC has not been there. Changes A.
fm_need:
                push    hl
                push    de
                call    fm_area
                pop     de
                pop     hl
                ret     c
                jp      call_syntax

; IX = the work area; NC: there is none. Changes AF, DE and HL.
fm_area:
                call    work_cell
                ld      a,(hl)
                rrca
                ret     nc
                add     a,a
                ld      e,a
                inc     hl
                ld      d,(hl)
                push    de
                pop     ix
                scf
                ret

;--------------------------------
; CALL MUSIC
fm_music:
                ld      de,B_KBUF + fm_again_end - fm_again
                ld      a,l             ; from the text in BUF?
                cp      (B_KBUF + fm_again_hl - fm_again) & $FF
                jr      nz,fm_music_new
                ld      a,h
                cp      B_KBUF / 256
                jp      z,fm_music_go
fm_music_new:
                                        ; the drums, how many FM voices, their channels
                push    hl
                ld      hl,fm_default
                ld      bc,5
                ldir
                pop     hl
                call    call_look
                cp      '('
                jr      nz,fm_music_read
                inc     hl
                ld      c,2             ; the drums: 0 or 1
                call    fm_byte
                ld      ix,B_KBUF + fm_again_end - fm_again
                ld      (ix + 0),a
                ld      (ix + 1),0
                ld      b,9
                or      a
                jr      z,fm_music_max
                ld      b,6
fm_music_max:
                call    fm_comma
                jr      nz,fm_music_close
                cp      ','
                jr      z,fm_music_chans
                push    bc
                push    ix
                ld      c,1
                call    fm_byte
                pop     ix
                pop     bc
fm_music_chans:
                call    fm_comma
                jr      nz,fm_music_close
                push    bc
                push    ix
                ld      c,10
                call    fm_byte
                pop     ix
                pop     bc
                or      a
                jp      z,call_illegal
                ld      e,a
                ld      a,b
                sub     e
                jp      c,call_illegal
                ld      b,a
                push    hl
                push    ix
                pop     hl
                inc     (ix + 1)
                ld      a,(ix + 1)
                inc     a
                add     a,l
                ld      l,a
                ld      (hl),e
                pop     hl
                jr      fm_music_chans
fm_music_close:
                call    call_expect
                db      ')'
fm_music_read:
                call    call_look
                or      a
                jr      z,fm_music_clear
                cp      ':'
                jp      nz,call_syntax
; Memory, variables and the stack are CLEAR's work: BASIC goes on with a CLEAR in
; BUF and with CALL MUSIC behind it, which comes back to fm_music_go.
fm_music_clear:
                push    hl
                ld      hl,fm_again
                ld      de,B_KBUF
                ld      bc,fm_again_end - fm_again
                ldir
                pop     hl
                ld      (B_KBUF + fm_again_text - fm_again),hl
                ld      hl,(B_MEMSIZ)
                ld      de,(B_STKTOP)
                or      a
                sbc     hl,de
                ld      (B_KBUF + fm_again_room - fm_again),hl
                call    fm_area
                ld      hl,(HIMEM)
                jr      c,fm_music_top  ; it has its RAM
                ld      de,-FA_SIZE
                add     hl,de
                res     0,l
fm_music_top:
                ld      (B_KBUF + fm_again_top - fm_again),hl
                ld      hl,B_KBUF
                ld      ix,BAS_NEWSTT
                jp      call_basic

fm_again:
                db      ":",T_CLEAR,T_INT
fm_again_room:
                dw      0
                db      ",",T_HEX
fm_again_top:
                dw      0
                db      ":",T_CALL,"MUSIC"
fm_again_hl:
                db      0
fm_again_text:
                dw      0
fm_again_end:
fm_default:
                db      1,3,1,1,1       ; the drums and three FM voices

; Below HIMEM is room now. HIMEM = the work area.
fm_music_go:
                call    BIOS_GICINI
                di
                call    fm_area
                jr      c,fm_go_area
                ld      de,(HIMEM)
                ld      a,(H_PHYD)
                cp      $C9
                jr      z,fm_go_top     ; no disk
                ld      (RESV_TOP),de   ; MSX-DOS stays below it
fm_go_top:
                push    de
                pop     ix
                inc     e
                ld      (hl),e
                inc     hl
                ld      (hl),d
                push    ix
                pop     hl
                ld      bc,FA_SIZE - 2
                call    clear
                ld      hl,H_TIMI
                ld      de,fm_tick
                ld      b,FA_TIMI
                call    fm_hook
                ld      hl,H_PLAY
                ld      de,fm_play
                ld      b,FA_PLAY
                call    fm_hook
fm_go_area:
                ld      (ix + FA_ON),0
                ld      (ix + FA_PEND),0
                ld      (ix + FA_BGM),1
                ld      (ix + FA_TEMPER),9
                ld      (ix + FA_PITCH),0
                ld      (ix + FA_TRANS),0
                ld      (ix + FA_TRANS + 1),0
                ld      (ix + FA_STRUCK),$20
                ld      (ix + FA_ACCENT),0
        IF CARTRIDGE
                ld      hl,FMPAC_PORTS
                set     0,(hl)
        ENDIF
                ld      a,(BIOS_ID1)    ; bit 7: a 50 Hz machine. As on the references
                and     $80             ; the VDP may say otherwise
                ld      (ix + FA_50HZ),a
                ld      a,$38           ; the chip: every register 0
                ld      e,0
fm_go_reg:
                call    wrtopl
                dec     a
                jp      p,fm_go_reg
                                        ; the voices
                push    ix
                pop     hl
                ld      bc,FA_VOICES
                add     hl,bc
                push    hl
                pop     iy
                ld      hl,B_KBUF + fm_again_end - fm_again
                ld      b,(hl)          ; the drums?
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      (ix + FA_FMS),a
                add     a,b
                ld      (ix + FA_PSGA),a
                add     a,3
                ld      (ix + FA_COUNT),a
                ld      (ix + FA_DRUM),$FF
                push    bc
                push    hl
                push    ix              ; DE = the first queue, behind the voices
                pop     hl
                ld      bc,FA_VOICES
                add     hl,bc
                ld      c,FV_SIZE
fm_go_rings:
                add     hl,bc
                dec     a
                jr      nz,fm_go_rings
                ex      de,hl
                pop     hl
                ld      b,(ix + FA_FMS)
                inc     b
                xor     a               ; the channel
                jr      fm_go_next
fm_go_fm:
                push    bc
                ld      c,(hl)
                inc     hl
                push    hl
                ld      b,0             ; an FM voice
                call    fm_init
                pop     hl
                pop     bc
                add     a,(iy - (FV_SIZE - FV_CHANS))
fm_go_next:
                djnz    fm_go_fm
                pop     bc
                dec     b
                jr      nz,fm_go_psg
                ld      a,(ix + FA_FMS)
                ld      (ix + FA_DRUM),a
                push    de
                ld      hl,fm_drum_regs
                call    fm_regs
                pop     de
                ld      bc,$0101
                xor     a
                call    fm_init
                push    de
                ld      c,0
                call    fm_drum_vols
                pop     de
fm_go_psg:
                xor     a
fm_go_psg_lp:
                ld      bc,$0201
                call    fm_init
                inc     a
                cp      3
                jr      nz,fm_go_psg_lp
                push    ix
                pop     hl
                ld      bc,FA_USER
                add     hl,bc
                ld      e,63
                call    fm_voice_data
                ei
                ld      hl,(B_KBUF + fm_again_text - fm_again)
                or      a
                ret

; Sets the voice at IY up. In: A = its channel, B = its kind, C = its channels,
; DE = its queue. Out: IY and DE for the next one. Keeps A.
fm_init:
                push    af
                ld      (iy + FV_CHAN),a
                ld      (iy + FV_CHANS),c
                ld      (iy + FV_KIND),b
                ld      (iy + FV_RING),e
                ld      (iy + FV_RING + 1),d
                ld      c,b
                ld      b,0
                ld      hl,fm_sizes
                add     hl,bc
                ld      l,(hl)
                ld      (iy + FV_RSIZE),l
                ld      h,b
                add     hl,de
                push    hl
                ld      (iy + FV_GET),b
                ld      (iy + FV_PUT),b
                ld      (iy + FV_NOTE),1
                call    fm_default_set
                ld      a,(iy + FV_KIND)
                or      a
                call    z,fm_set_voice  ; voice 0
                ld      de,FV_SIZE
                add     iy,de
                pop     de
                pop     af
                ret
fm_sizes:
                db      35,57,30

; What IY's strings have set, as it was after CALL MUSIC. Changes AF.
fm_default_set:
                ld      (iy + FV_OCT),4
                ld      (iy + FV_L),4
                ld      (iy + FV_T),120
                ld      (iy + FV_Q),8
                ld      (iy + FV_ATVOL),0
                ld      a,(iy + FV_KIND)
                cp      1
                ld      a,3             ; V8
                jr      c,fm_default_vol
                ld      a,1
                jr      z,fm_default_vol
                ld      a,8
fm_default_vol:
                ld      (iy + FV_VOL),a
                ret

fm_drum_regs:
                db      $0E,$20, $16,$20, $17,$50, $18,$C0
                db      $26,$05, $27,$05, $28,$01, $FF
fm_regs:
                ld      a,(hl)
                inc     hl
                bit     7,a
                ret     nz
                ld      e,(hl)
                inc     hl
                call    wrtopl
                jr      fm_regs

; HL = a hook: its five bytes go behind the call of DE, which is put at B in the
; work area; the hook goes there. H.PLAY's bytes are not kept.
fm_hook:
                push    hl
                push    de
                push    ix
                pop     hl
                ld      e,b
                ld      d,0
                add     hl,de
                ex      de,hl           ; DE = the place
                pop     bc
                ld      a,$F7           ; rst $30: a call to another slot
                ld      (de),a
                push    de
                inc     de
                push    de
                push    bc
                call    own_slot
                pop     bc
                pop     de
                ld      (de),a
                inc     de
                ld      a,c
                ld      (de),a
                inc     de
                ld      a,b
                ld      (de),a
                inc     de
                pop     bc              ; the place
                pop     hl              ; the hook
                ld      a,l
                cp      H_PLAY & $FF
                jr      z,fm_hook_play
                push    hl
                push    bc
                ld      bc,5
                ldir
                ld      a,$C9
                ld      (de),a
                pop     bc
                pop     hl
                jr      fm_hook_set
fm_hook_play:                           ; back to behind the statement PLAY
                ld      a,$F1           ; pop af
                ld      (de),a
                inc     de
                ld      a,$C9
                ld      (de),a
fm_hook_set:
                ld      (hl),$C3
                inc     hl
                ld      (hl),c
                inc     hl
                ld      (hl),b
                ret

; A = this ROM's slot. Changes everything but IX and IY.
own_slot:
                in      a,(PSL_STAT)
                rrca
                rrca
                and     3
                ld      c,a
                add     a,EXPTBL & $FF
                ld      l,a
                ld      h,EXPTBL / 256
                ld      a,(hl)
                and     $80
                or      c
                ret     p
                ld      c,a
                inc     l
                inc     l
                inc     l
                inc     l
                ld      a,(hl)
                and     $0C
                or      c
                ret

;--------------------------------
; A = the byte at HL, less than C, or an error.
fm_byte:
                push    bc
                call    call_getbyt
                pop     bc
                ld      a,e
                cp      c
                ret     c
                jp      call_illegal

; Z: there was a comma, HL behind it, A the character there.
fm_comma:
                call    call_look
                cp      ','
                ret     nz
                inc     hl
                call    call_look
                cp      a
                ret

; `(` and a number as an address, to DE; IX = the work area.
fm_number:
                call    call_expect
                db      '('
                ld      ix,BAS_FRMQNT
                call    call_basic
                jp      fm_need

; The number DE, with a second one that MSX-MUSIC has no use for, and `)`.
fm_two_numbers:
                call    fm_number
                push    de
                call    fm_comma
                jr      nz,fm_number_end
                ld      ix,BAS_FRMQNT
                call    call_basic
                jr      fm_number_end
; The byte E, D = 0, and `)`.
fm_one_number:
                call    fm_need
                call    call_expect
                db      '('
                call    call_getbyt
                push    de
fm_number_end:
                call    fm_close
                pop     de
                jp      fm_need

fm_close:
                call    call_expect
                db      ')'
                or      a
                ret

; CALL PITCH(Hz): 410 to 459 for the A of octave 4. Another number is let by.
fm_pitch:
                call    fm_two_numbers
                push    hl
                ld      hl,-410
                add     hl,de
                ld      a,h
                or      a
                jr      nz,fm_illegal_hl
                ld      a,l
                cp      50
fm_illegal_hl:
                jp      nc,call_illegal
                ld      de,fm_pitches
                add     hl,de
                ld      a,(hl)
                ld      (ix + FA_PITCH),a
                pop     hl
; The notes that sound get their pitch again.
fm_repitch:
                push    hl
                ld      b,(ix + FA_FMS)
                inc     b
                call    fm_first
                jr      fm_repitch_next
fm_repitch_lp:
                push    bc
                di
                call    fm_put_pitch
                ei
                pop     bc
                ld      de,FV_SIZE
                add     iy,de
fm_repitch_next:
                djnz    fm_repitch_lp
                pop     hl
                or      a
                ret

; IY = the first voice. Changes DE.
fm_first:
                push    ix
                pop     iy
                ld      de,FA_VOICES
                add     iy,de
                ret

; CALL TEMPER(n): one of 22 tunings
fm_temper:
                call    fm_one_number
                ld      a,d
                or      a
                jr      nz,fm_illegal
                ld      a,e
                cp      22
                jr      nc,fm_illegal
                ld      (ix + FA_TEMPER),a
                or      a
                ret

; CALL TRANSPOSE(cents)
fm_transpose:
                call    fm_two_numbers
                push    hl
                ld      hl,12799
                add     hl,de
                ld      bc,2 * 12799 + 1
                or      a
                sbc     hl,bc
                jr      nc,fm_illegal
                pop     hl
                di
                ld      (ix + FA_TRANS),e
                ld      (ix + FA_TRANS + 1),d
                ei
                jr      fm_repitch

; CALL BGM(n): 0: PLAY waits until the music is over
fm_bgm:
                call    fm_one_number
                ld      a,d
                or      a
                jr      nz,fm_illegal
                ld      a,e
                cp      2
                jr      nc,fm_illegal
                ld      (ix + FA_BGM),a
                or      a
                ret
fm_illegal:
                jp      call_illegal

; CALL STOPM
fm_stopm:
                call    fm_need
                push    hl
                call    fm_stop
                pop     hl
                or      a
                ret

fm_stop:
                call    BIOS_GICINI
                call    fm_area
                ret     nc
                di
                call    fm_first
                ld      b,(ix + FA_COUNT)
                ld      de,FV_SIZE
fm_stop_lp:
                call    fm_default_set
                add     iy,de
                djnz    fm_stop_lp
                call    fm_quiet
                ei
                ret

; CALL AUDREG(register,value[,0])
fm_audreg:
                call    fm_need
                call    call_expect
                db      '('
                call    call_getbyt
                push    de
                call    call_expect
                db      ','
                call    call_getbyt
                push    de
                call    fm_comma
                ld      e,0
                call    z,call_getbyt
                push    de
                call    fm_close
                pop     de
                ld      a,e             ; the third number may only be 0
                pop     de
                pop     bc
                or      a
                jp      nz,call_illegal
                ld      a,c
                call    fm_register
                jp      c,call_illegal
                di
                call    wrtopl
                ei
                or      a
                ret

; CALL PLAY(n,variable): -1 if voice n plays, 0 if not; n = 0: any
fm_playing:
                call    fm_need
                call    call_expect
                db      '('
                ld      c,(ix + FA_COUNT)
                inc     c
                call    fm_byte
                push    af
                call    call_expect
                db      ','
                ld      ix,BAS_PTRGET
                call    call_basic
                ld      a,(B_VALTYP)
                cp      3
                jp      z,call_type
                call    fm_need
                pop     bc              ; B = n
                push    hl
                push    de
                ld      a,(MUSICF)      ; 0: BEEP or an error has ended it
                or      a
                jr      z,fm_playing_none
                ld      a,(ix + FA_ON)
                or      a
                jr      z,fm_playing_none
                ld      a,(ix + FA_PEND)
                or      a
                jr      nz,fm_playing_yes
                inc     b
                dec     b
                jr      z,fm_playing_yes
                dec     b
                call    fm_voice_iy
                ld      a,(iy + FV_ENDED)
                or      a
                jr      z,fm_playing_yes
fm_playing_none:
                xor     a
                jr      fm_playing_is
fm_playing_yes:
                ld      a,$FF
fm_playing_is:
                pop     hl
                ld      c,a             ; $FF or 0
                ld      a,(B_VALTYP)
                ld      b,a
                cp      2
                jr      z,fm_playing_int
                xor     a
                bit     0,c
                jr      z,fm_playing_zero
                ld      (hl),$C1        ; -1 in decimal
                inc     hl
                ld      (hl),$10
                inc     hl
                dec     b
                dec     b
fm_playing_zero:
                ld      c,a
fm_playing_int:
                ld      (hl),c
                inc     hl
                djnz    fm_playing_int
                pop     hl
                jp      fm_close        ; without `)` the variable is set all the same

; IY = voice B. Changes AF, B and DE.
fm_voice_iy:
                call    fm_first
                ld      de,FV_SIZE
                inc     b
                jr      fm_voice_iy_next
fm_voice_iy_lp:
                add     iy,de
fm_voice_iy_next:
                djnz    fm_voice_iy_lp
                ret

; CALL VOICE([@n][,[@n]]...)
fm_voice:
                call    fm_need
                call    call_expect
                db      '('
                ld      b,0
fm_voice_lp:                             ; nine places, and a comma may follow the ninth
                ld      a,b
                cp      9
                jp      z,fm_close
                call    call_look
                cp      ','
                jr      z,fm_voice_next
                push    bc
                cp      '@'
                jr      z,fm_voice_number
                call    fm_voice_array  ; an array: its voice becomes number 63
                push    hl
                ex      de,hl
                call    fm_user
                ld      bc,UV_SIZE
                di
                ldir
                ei
                pop     hl
                ld      a,63
                jr      fm_voice_have
fm_voice_number:
                inc     hl
                ld      c,64
                call    fm_byte
fm_voice_have:
                pop     bc
                push    bc
                push    hl
                push    af
                call    fm_need
                bit     7,(ix + FA_DRUM)
                jr      nz,fm_voice_set
                ld      a,b             ; the drums have the last three channels
                cp      6
                jr      c,fm_voice_set
                pop     af
                jr      fm_voice_no
fm_voice_set:
                pop     af
                ld      c,b
                di
                call    fm_set_chan
                ei
fm_voice_no:
                pop     hl
                pop     bc
fm_voice_next:
                inc     b
                call    fm_comma
                jr      z,fm_voice_lp
                jp      fm_close

;--------------------------------
; CALL VOICE COPY(from,to): 32 bytes from a voice that is not the chip's own, or
; from an array to voice 63
fm_voice_copy:
                call    fm_need
                call    call_expect
                db      '('
                call    fm_voice_at
                jr      nz,fm_copy_array
                push    af
                push    hl
                ld      hl,UV_BUF
                call    fm_voice_get
                pop     hl
                pop     af
                jr      fm_copy_to
fm_copy_array:
                call    fm_voice_array
                push    hl
                ex      de,hl
                ld      de,UV_BUF
                ld      bc,UV_SIZE
                ldir
                pop     hl
                or      $FF             ; an array: only to a voice
fm_copy_to:
                push    af
                call    call_expect
                db      ','
                call    fm_voice_at
                jr      z,fm_copy_voice
                pop     af
                inc     a
                jp      z,call_illegal
                call    fm_voice_array
                jr      fm_copy_put
fm_copy_voice:
                pop     bc
                cp      63
                jp      nz,call_illegal
                call    fm_user
fm_copy_put:                            ; DE = where to
                call    fm_close
                push    hl
                ld      hl,UV_BUF
                ld      bc,UV_SIZE
                di
                ldir
                ei
                pop     hl
                ret

; DE = the place of voice 63. Changes AF; IX = the work area.
fm_user:
                push    hl
                call    fm_need
                push    ix
                pop     hl
                ld      de,FA_USER
                add     hl,de
                ex      de,hl
                pop     hl
                ret

; Z: A = the voice behind an `@`, HL behind it. NZ: there is no `@`.
fm_voice_at:
                call    call_look
                cp      '@'
                ret     nz
                inc     hl
                ld      c,64
                call    fm_byte
                cp      a
                ret

; DE = the first of 32 bytes or more in the array at HL.
fm_voice_array:
                call    call_look
                cp      T_TIMES
                jp      z,call_illegal
                call    call_array
                ld      bc,-UV_SIZE
                add     hl,bc
                pop     hl
                ret     c
                jp      call_illegal

; Voice A in 32 bytes to HL. An error if it is one of the chip's.
fm_voice_get:
                cp      63
                jr      z,fm_voice_mine
                ld      e,a
                push    hl
                call    fm_voice_inst
                pop     hl
                or      a
                jp      nz,call_illegal
                jr      fm_voice_data
fm_voice_mine:
                push    hl
                call    fm_need
                push    ix
                pop     hl
                ld      de,FA_USER
                add     hl,de
                pop     de
                ld      bc,UV_SIZE
                ldir
                ret

; Voice E of the ROM in 32 bytes to HL. Changes AF, BC, DE and HL.
fm_voice_data:
                push    iy
                push    hl
                push    hl
                push    de
                ld      bc,UV_SIZE - 1
                call    clear
                pop     de
                pop     hl
                pop     iy
                push    de
                ld      a,e
                call    voice_addr
                ld      b,4
fm_voice_data_lp:
                ld      a,(hl)
                ld      (iy + UV_OP),a
                inc     hl
                ld      a,(hl)
                ld      (iy + UV_CAR),a
                inc     hl
                inc     iy
                djnz    fm_voice_data_lp
                ld      a,(iy + UV_CAR + 1 - 4)
                ld      c,a
                and     $C0
                ld      (iy + UV_CAR + 1 - 4),a
                ld      a,c
                and     $18
                ld      (iy + UV_WAVE - 4),a
                ld      a,c
                and     7
                add     a,a
                ld      (iy + UV_FEED - 4),a
                pop     de
                call    fm_cents
                ld      (iy + UV_TRANS - 4),l
                ld      (iy + UV_TRANS + 1 - 4),h
                pop     iy
                ret

; A = the chip's own voice * 16 that voice E is, or 0. Changes D and HL.
fm_voice_inst:
                ld      hl,fm_chip
                ld      d,0
                add     hl,de
                ld      a,(hl)
                ret

; HL = voice E's transposition in cents. Changes AF and D.
fm_cents:
                ld      hl,fm_shifts
                ld      d,0
                add     hl,de
                ld      a,(hl)
                ld      l,a
                add     a,a
                sbc     a,a
                ld      h,a
                push    de
                ld      d,h
                ld      e,l
                add     hl,hl
                add     hl,de
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,de           ; * 25
                add     hl,hl
                add     hl,hl
                pop     de
                ret

;--------------------------------
; PLAY, from H.PLAY. HL = the text behind it.
fm_play:
                ei
                call    fm_need
                ld      c,(ix + FA_PSGA)
                call    call_look
                cp      '#'
                jr      nz,fm_play_strings
                inc     hl
                push    bc
                ld      c,4
                call    fm_byte
                pop     bc
                cp      1
                jp      z,call_illegal  ; MIDI
                or      a
                jr      z,fm_play_comma
                ld      c,0
fm_play_comma:
                call    call_expect
                db      ','
fm_play_strings:
                ld      b,0             ; C = the first voice, B = strings
fm_play_string:
                call    fm_need
                ld      a,b
                add     a,c
                cp      (ix + FA_COUNT)
                jp      nc,call_syntax
                call    call_look
                or      a
                jr      z,fm_play_missing
                cp      ':'
                jr      nz,fm_play_there
fm_play_missing:
                ld      e,24
                jp      call_error
fm_play_there:
                push    bc
                ld      ix,BAS_FRMEVL
                call    call_basic
                push    hl
                ld      ix,BAS_FRESTR
                call    call_basic
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                pop     hl
                pop     bc
                push    de              ; the strings wait on the stack
                push    af
                inc     b
                call    fm_comma
                jr      z,fm_play_string
                or      a
                jr      z,fm_play_all
                cp      ':'
                jp      nz,call_syntax
fm_play_all:
                exx
                ld      hl,FP_BASE
                ld      bc,12 * FP_SIZE - 1
                call    clear
                exx
                ld      (FP_TEXT),hl
                ld      a,b
                add     a,c
                ld      l,a             ; their places, from the last one
                ld      h,0
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,hl
                ld      de,FP_BASE
                add     hl,de
                push    hl
                pop     ix
                ld      de,-FP_SIZE
fm_play_place:
                add     ix,de
                pop     af
                pop     hl
                ld      (ix + FP_PTR),l
                ld      (ix + FP_PTR + 1),h
                ld      (ix + FP_LEFT),a
                djnz    fm_play_place
                ld      hl,(FP_TEXT)
                push    hl
                call    fm_need
                ld      (ix + FA_COUNTED),0
                di
                ld      a,(ix + FA_ON)
                or      a
                jr      z,fm_play_empty
                ld      a,(MUSICF)
                rlca
                jr      c,fm_play_ei    ; this PLAY goes on behind the music
                call    fm_quiet        ; a BEEP in this frame: the player has not seen it yet
fm_play_empty:
                call    fm_empty        ; what an error may have left
fm_play_ei:
                ei
; Every voice goes on with its string until its queue is full or it is done.
fm_play_pass:
                call    fm_need
                call    fm_first
                ld      b,(ix + FA_COUNT)
                ld      c,0             ; voices that are not done
                ld      ix,FP_BASE
fm_play_voice:
                ld      a,(ix + FP_DONE)
                or      a
                jr      nz,fm_play_done
                push    bc
                call    fm_read
                pop     bc
                jr      c,fm_play_done
                inc     c
fm_play_done:
                ld      de,FP_SIZE
                add     ix,de
                ld      e,FV_SIZE
                add     iy,de
                djnz    fm_play_voice
                push    bc
                call    fm_start        ; a queue is full, or all is there
                pop     bc
                ld      a,c
                or      a
                jr      z,fm_play_ready
                call    fm_wait
                jr      nc,fm_play_pass
                jr      fm_play_end
fm_play_ready:
                ld      a,(ix + FA_BGM)
                or      a
                jr      nz,fm_play_end
fm_play_bgm:
                ld      a,(ix + FA_ON)
                or      a
                jr      z,fm_play_end
                call    fm_wait
                jr      nc,fm_play_bgm
fm_play_end:
                pop     hl
                or      a
                ret

; Waits a frame. C: CTRL-STOP; the music has stopped, and BASIC stops behind the
; statement.
fm_wait:
                ei
                halt
                call    BIOS_BREAKX
                ret     nc
                call    fm_stop
                ld      a,3
                ld      (B_INTFLG),a
                scf
                ret

; This PLAY may sound. Out: IX = the work area.
fm_start:
                call    fm_need
                ld      a,(ix + FA_COUNTED)
                or      a
                ret     nz
                di
                inc     (ix + FA_COUNTED)
                inc     (ix + FA_PEND)
                ld      a,(ix + FA_ON)
                or      a
                jr      nz,fm_start_end
                ld      (ix + FA_ON),1
                ld      (ix + FA_LIVE),0
                ld      a,$87           ; bit 7: this player; the BIOS's
                ld      (MUSICF),a      ; leaves the three voices alone
fm_start_end:
                ei
                ret

;--------------------------------
; Reads on in the string at IX for the voice at IY. C: it is at its end.
fm_read:
                call    fm_room
                cp      FQ_ROOM
                ccf
                ret     nc              ; the queue is full
                call    fm_char
                jr      z,fm_read_end
                ld      c,a
                ld      a,(iy + FV_KIND)
                dec     a
                ld      hl,fm_letters
                jr      nz,fm_read_find
                ld      hl,fm_drum_letters
fm_read_find:
                ld      a,(hl)
                inc     hl
                or      a
                jp      z,fm_bad
                cp      c
                jr      z,fm_read_do
                inc     hl
                inc     hl
                jr      fm_read_find
fm_read_do:
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ld      de,fm_read
                push    de
                jp      (hl)
fm_read_end:
                ld      a,(ix + FP_DEPTH)
                or      a
                jr      z,fm_read_done
                dec     a               ; back to the string X left
                ld      (ix + FP_DEPTH),a
                call    fm_stacked
                ld      a,(hl)
                ld      (ix + FP_PTR),a
                inc     hl
                ld      a,(hl)
                ld      (ix + FP_PTR + 1),a
                inc     hl
                ld      a,(hl)
                ld      (ix + FP_LEFT),a
                jr      fm_read
fm_read_done:
                ld      a,(ix + FP_GROUP)
                or      (ix + FP_GROUP + 1)
                jr      nz,fm_bad
                ld      (ix + FP_DONE),1
                ld      (iy + FV_REST),0
                call    fm_put          ; A = 0: the end
                scf
                ret

; The error leaves the music silent, as BASIC's GICINI does.
fm_bad:
                call    fm_stop
                jp      call_illegal

; HL = the place of string A on X's stack.
fm_stacked:
                ld      e,a
                add     a,a
                add     a,e
                add     a,FP_STACK
                ld      e,a
                ld      d,0
                push    ix
                pop     hl
                add     hl,de
                ret

; The next character in upper case, without blanks; Z: there is none. Changes HL.
fm_char:
                ld      a,(ix + FP_LEFT)
                or      a
                ret     z
                dec     (ix + FP_LEFT)
                ld      l,(ix + FP_PTR)
                ld      h,(ix + FP_PTR + 1)
                ld      a,(hl)
                inc     hl
                ld      (ix + FP_PTR),l
                ld      (ix + FP_PTR + 1),h
                cp      ' '
                jr      z,fm_char
                cp      'a'
                jr      c,fm_char_upper
                cp      'z' + 1
                jr      nc,fm_char_upper
                and     $DF
fm_char_upper:
                or      a
                ret

; Is A the next character? Z: yes, and it is read. Changes AF, HL.
fm_next_is:
                push    bc
                ld      b,a
                call    fm_char
                jr      z,fm_next_not
                cp      b
                jr      z,fm_next_end
                call    fm_unread
fm_next_not:
                or      1
fm_next_end:
                pop     bc
                ret
fm_unread:
                inc     (ix + FP_LEFT)
                ld      l,(ix + FP_PTR)
                ld      h,(ix + FP_PTR + 1)
                dec     hl
                ld      (ix + FP_PTR),l
                ld      (ix + FP_PTR + 1),h
                ret

; DE = the number that follows, or a variable: `=A;`. C: there is none. Changes
; AF, BC and HL.
fm_num:
                ld      de,0
                call    fm_char
                scf
                ret     z
                cp      '='
                jr      z,fm_num_var
                call    fm_digit
                jr      nc,fm_num_lp
                call    fm_unread
                scf
                ret
fm_num_lp:
                ld      h,d             ; DE = DE * 10 + A
                ld      l,e
                add     hl,hl
                jr      c,fm_bad
                add     hl,hl
                jr      c,fm_bad
                add     hl,de
                jr      c,fm_bad
                add     hl,hl
                jr      c,fm_bad
                ld      e,a
                ld      d,0
                add     hl,de
                jp      c,fm_bad
                ex      de,hl
                call    fm_char
                ret     z
                call    fm_digit
                jr      nc,fm_num_lp
                call    fm_unread
                or      a
                ret
fm_digit:                               ; NC: A = the digit; C: A as it was
                cp      '0'
                ret     c
                cp      '9' + 1
                ccf
                ret     c
                sub     '0'
                ret
fm_num_var:
                call    fm_name
                push    ix
                push    iy
                ld      ix,BAS_FRMQNT
                call    call_basic
                pop     iy
                pop     ix
                call    fm_letter       ; other things behind the name are let by
                ret     nc
fm_num_bad:
                jp      fm_bad

; C: at HL is a letter. Changes A.
fm_letter:
                ld      a,(hl)
                sub     'A'
                cp      26
                ret

; HL = the variable's name up to `;`, as a text of its own.
fm_name:
                ld      de,FP_NAME
                ld      b,FP_NAMELEN - 1
fm_name_lp:
                call    fm_char
                jr      z,fm_num_bad
                cp      ';'
                jr      z,fm_name_end
                ld      (de),a
                inc     de
                djnz    fm_name_lp
                jr      fm_num_bad
fm_name_end:
                xor     a
                ld      (de),a
                ld      hl,FP_NAME
                call    fm_letter
                jr      nc,fm_num_bad
                ret

; A = the number that follows, from B to C, or an error; without one, E as it was.
fm_num_range:
                push    bc
                push    de
                call    fm_num
                jr      c,fm_range_none
                pop     bc
                jr      fm_range_have
fm_range_none:
                pop     de
                ld      d,0
fm_range_have:
                pop     bc
; DE from B to C, to A.
fm_range:
                ld      a,d
                or      a
                jr      nz,fm_num_bad
                ld      a,e
                cp      b
                jr      c,fm_num_bad
                dec     a
                cp      c
                jr      c,fm_range_ok
                inc     a               ; (C may be 255)
                jr      nz,fm_num_bad
                ret
fm_range_ok:
                inc     a
                ret

fm_letters:
                db      'O'
                dw      fc_octave
                db      'L'
                dw      fc_length
                db      'R'
                dw      fc_rest
                db      'V'
                dw      fc_volume
                db      '&'
                dw      fc_tie
                db      'T'
                dw      fc_tempo
                db      'N'
                dw      fc_number
                db      '>'
                dw      fc_up
                db      '<'
                dw      fc_down
                db      'Q'
                dw      fc_gate
                db      '@'
                dw      fc_at
                db      '{'
                dw      fc_open
                db      '}'
                dw      fc_shut
                db      'S'
                dw      fc_shape
                db      'M'
                dw      fc_period
                db      'X'
                dw      fc_string
                db      'Y'
                dw      fc_register
                db      'A'
                dw      fc_note
                db      'B'
                dw      fc_note
                db      'C'
                dw      fc_note
                db      'D'
                dw      fc_note
                db      'E'
                dw      fc_note
                db      'F'
                dw      fc_note
                db      'G'
                dw      fc_note
                db      0
fm_drum_letters:
                db      'B'
                dw      fc_drum
                db      'S'
                dw      fc_drum
                db      'M'
                dw      fc_drum
                db      'C'
                dw      fc_drum
                db      'H'
                dw      fc_drum
                db      'R'
                dw      fc_rest
                db      'T'
                dw      fc_tempo
                db      'V'
                dw      fc_volume
                db      '@'
                dw      fc_drum_at
                db      'Y'
                dw      fc_register
                db      'X'
                dw      fc_string
                db      0

fc_octave:
                ld      bc,$0108
                ld      e,4
                call    fm_num_range
                ld      (iy + FV_OCT),a
                ret
fc_up:
                ld      a,(iy + FV_OCT)
                inc     a
                cp      9
                jr      fc_octave_set
fc_down:
                ld      a,(iy + FV_OCT)
                dec     a
                cp      1
                ccf
fc_octave_set:
                jp      nc,fm_bad
                ld      (iy + FV_OCT),a
                ret
fc_length:
                ld      bc,$0100 + FM_SHORTEST
                ld      e,4
                call    fm_num_range
                ld      (iy + FV_L),a
                ret
fc_tempo:
                ld      bc,$20FF
                ld      e,120
                call    fm_num_range
                ld      (iy + FV_T),a
                ret
fc_gate:
                ld      bc,$0108
                ld      e,8
                bit     1,(iy + FV_KIND)
                jr      z,fc_gate_num
                ld      b,0             ; the PSG has none and takes a 0 too
fc_gate_num:
                call    fm_num_range
                ld      (iy + FV_Q),a
                ret
fc_tie:
                ld      (ix + FP_TIE),$80
                ret

fc_volume:
                ld      bc,$000F
                ld      e,8
                call    fm_num_range
                ld      c,a
                ld      a,(iy + FV_KIND)
                cp      2
                ld      a,c
                jr      z,fc_volume_put
                ld      a,15
                sub     c
                srl     a
                bit     0,(iy + FV_KIND)
                jr      z,fc_volume_put
                srl     a
fc_volume_put:
                ld      e,a
                ld      a,FQ_VOL
; Puts the codes A and E in.
fm_put2:
                di
                call    fm_put
                ld      a,e
                call    fm_put
                ei
                ret

; @ and a voice, V, W; on the drums V and A
fc_at:
                ld      a,'W'
                call    fm_next_is
                jr      z,fc_wait
                ld      a,'V'
                call    fm_next_is
                jr      z,fc_atvol
                call    fm_num
                jp      c,fm_bad
                ld      bc,$003F
                call    fm_range
                ld      e,a
                ld      a,(iy + FV_KIND)
                or      a
                ret     nz
                ld      a,FQ_VOICE
                jr      fm_put2
fc_drum_at:
                ld      a,'V'
                call    fm_next_is
                jr      z,fc_atvol
                ld      a,'A'
                call    fm_next_is
                jp      nz,fm_bad
                ld      bc,$000F
                call    fm_must
                ld      e,a
                ld      a,15
                sub     e
                srl     a
                srl     a
                ld      e,a
                ld      a,FQ_ACCENT
                jr      fm_put2
fc_atvol:
                ld      bc,$007F
                bit     1,(iy + FV_KIND)
                jr      z,fc_atvol_fm
                push    bc              ; the PSG has none; no number is needed at the
                call    fm_num          ; string's end
                pop     bc
                jp      nc,fm_range
                call    fm_char
                ret     z
                jp      fm_bad
fc_atvol_fm:
                call    fm_must
                rrca
                rrca
                rrca
                rrca
                and     7
                xor     7
                ld      e,a
                ld      a,FQ_ATVOL
                jr      fm_put2
fm_must:                                ; as fm_num_range, but it must be there
                push    bc
                call    fm_num
                pop     bc
                jp      nc,fm_range
                jp      fm_bad

fc_wait:
                call    fm_num
                jr      nc,fc_wait_num
                call    fm_char         ; no number: on FM what L says, and only at the
                call    nz,fm_unread    ; string's end
                ld      a,(iy + FV_KIND)
                jr      nz,fc_wait_more
                or      a
                jr      nz,fc_wait_quarter
                call    fm_default_len
                jr      fc_wait_put
fc_wait_more:
                or      a
                jp      z,fm_bad
fc_wait_quarter:
                ld      a,4             ; on the PSG a quarter
                call    fm_long
                call    fm_dots
                jr      fc_wait_put
fc_wait_num:
                ld      a,d
                or      e
                jp      z,fm_bad
                call    fm_duration_num
fc_wait_put:
                call    fm_frames
                ld      a,FQ_WAIT
                jr      fm_put_long
fc_rest:
                call    fm_num
                jr      nc,fc_rest_num
                ld      a,4             ; no number: a quarter, whatever L says, and no dots
                call    fm_long
                jr      fc_rest_put
fc_rest_num:
                ld      bc,$0100 + FM_SHORTEST
                call    fm_range
                call    fm_long
                call    fm_dots
fc_rest_put:
                call    fm_frames
                ld      a,FQ_REST
                bit     0,(iy + FV_KIND)
                jr      z,fm_put_long
                ld      c,0
                jp      fm_put_drum
; Puts the code A and the word DE in.
fm_put_long:
                di
                call    fm_put
                call    fm_put_de
                ei
                ret
fm_put_de:
                ld      a,e
                call    fm_put
                ld      a,d
                jp      fm_put

; Y register , value
fc_register:
                ld      bc,$00C8
                call    fm_must
                bit     1,(iy + FV_KIND) ; a PSG string reads it and does nothing
                scf
                ccf
                call    z,fm_register
                jp      c,fm_bad
                push    af
                ld      a,','
                call    fm_next_is
                jp      nz,fm_bad
                ld      bc,$00FF
                call    fm_must
                pop     de
                bit     1,(iy + FV_KIND)
                ret     nz
                ld      e,d             ; E = the register, D = the value
                ld      d,a
                ld      a,FQ_REG
                jr      fm_put_long

; C: the chip has no register A.
fm_register:
                cp      8
                ccf
                ret     nc              ; 0-7
                cp      14
                ret     c
                cp      57
                ccf
                ret     c
                cp      16
                ccf
                ret     nc              ; 14 and 15
                push    bc
                ld      c,a
                and     15
                cp      9
                ccf                     ; 16-24, 32-40, 48-56
                ld      a,c
                pop     bc
                ret

; The PSG's envelope. FM voices read the numbers and do nothing.
fc_shape:
                ld      bc,$000F
                ld      e,1
                call    fm_num_range
                or      $10
                ld      e,a
                ld      a,(iy + FV_KIND)
                or      a
                ret     z
                ld      a,FQ_SHAPE
                jp      fm_put2
fc_period:
                call    fm_num
                jr      nc,fc_period_num
                ld      de,255
fc_period_num:
                ld      a,d
                or      e
                jp      z,fm_bad
                ld      a,(iy + FV_KIND)
                or      a
                ret     z
                ld      a,FQ_PERIOD
                jp      fm_put_long

; X string variable ;
fc_string:
                call    fm_name
                push    ix
                push    iy
                ld      ix,BAS_PTRGET
                call    call_basic
                pop     iy
                pop     ix
                ld      a,(hl)
                or      a
                jp      nz,fm_bad
                ld      a,(B_VALTYP)
                cp      3
                jr      nz,fc_string_type
                ld      a,(ix + FP_DEPTH)
                cp      FP_DEEP
                jp      nc,fm_bad
                inc     (ix + FP_DEPTH)
                push    de
                call    fm_stacked
                ld      a,(ix + FP_PTR)
                ld      (hl),a
                inc     hl
                ld      a,(ix + FP_PTR + 1)
                ld      (hl),a
                inc     hl
                ld      a,(ix + FP_LEFT)
                ld      (hl),a
                pop     hl
                ld      a,(hl)
                ld      (ix + FP_LEFT),a
                inc     hl
                ld      a,(hl)
                ld      (ix + FP_PTR),a
                inc     hl
                ld      a,(hl)
                ld      (ix + FP_PTR + 1),a
                ret
fc_string_type:
                call    fm_stop
                jp      call_type

; The drums: letters, each with `!` or without, then a length.
fc_drum:
                ld      hl,0            ; H = the drums, L = those with `!`
fc_drum_lp:
                push    hl
                ld      a,c
                ld      hl,fm_drum_letters
                ld      e,$20
fc_drum_bit:
                srl     e
                cp      (hl)
                inc     hl
                inc     hl
                inc     hl
                jr      nz,fc_drum_bit
                pop     hl
                ld      a,h
                or      e
                ld      h,a
                push    hl
                ld      a,'!'
                call    fm_next_is
                pop     hl
                ld      d,0
                jr      nz,fc_drum_plain
                ld      a,l
                or      e
                ld      l,a
                inc     d
fc_drum_plain:
                push    hl
                push    de
                call    fm_num
                pop     bc              ; B = 1 behind a `!`
                pop     hl
                jr      nc,fc_drum_len
                push    bc
                push    hl
                call    fm_char
                pop     hl
                pop     bc
                jp      z,fm_bad      ; the string ends without a length
                ld      c,a             ; another drum
                push    hl
                ld      hl,fm_drum_letters
                ld      b,5
fc_drum_is:
                cp      (hl)
                inc     hl
                inc     hl
                inc     hl
                jr      z,fc_drum_yes
                djnz    fc_drum_is
                jp      fm_bad
fc_drum_yes:
                pop     hl
                jr      fc_drum_lp
fc_drum_len:
                push    hl
                ld      a,d
                or      e
                jr      nz,fc_drum_num
                ld      e,16
fc_drum_num:
                ld      bc,$0100 + FM_SHORTEST
                call    fm_range
                call    fm_long
                call    fm_dots
                call    fm_frames
                pop     bc
                ld      a,b
                ld      b,c
                ld      c,a             ; C = the drums, B = those with `!`
; Puts in: the drums C and B, the length DE.
fm_put_drum:
                di
                ld      a,FQ_DRUM
                call    fm_put
                ld      a,c
                call    fm_put
                ld      a,b
                call    fm_put
                call    fm_put_de
                ei
                ret

; `{`: the notes up to `}` share the length behind it.
fc_open:
                ld      a,(iy + FV_KIND)
                or      (ix + FP_GROUP)
                or      (ix + FP_GROUP + 1)
                jp      nz,fm_bad
                ld      l,(ix + FP_PTR)
                ld      h,(ix + FP_PTR + 1)
                push    hl
                ld      a,(ix + FP_LEFT)
                push    af
                ld      b,0
fc_open_lp:
                call    fm_char
                jr      z,fc_open_bad
                cp      '='
                jr      z,fc_open_name
                cp      '}'
                jr      z,fc_open_len
                cp      'R'
                jr      z,fc_open_note
                cp      'N'
                jr      z,fc_open_note
                cp      'A'
                jr      c,fc_open_lp
                cp      'G' + 1
                jr      nc,fc_open_lp
fc_open_note:
                inc     b
                jr      fc_open_lp
fc_open_name:
                call    fm_char
                jr      z,fc_open_bad
                cp      ';'
                jr      nz,fc_open_name
                jr      fc_open_lp
fc_open_bad:
                jp      fm_bad
fc_open_len:
                inc     b
                dec     b
                jr      z,fc_open_bad
                push    bc
                call    fm_num
                jr      nc,fc_open_num
                ld      e,(iy + FV_L)
                ld      d,0
fc_open_num:
                ld      bc,$0100 + FM_SHORTEST
                call    fm_range
                pop     bc              ; B = the notes
                push    bc
                ld      c,a             ; together they may not be shorter than the
                xor     a               ; shortest note
fc_open_sum:
                add     a,c
                jp      c,fm_bad
                djnz    fc_open_sum
                cp      FM_SHORTEST + 1
                jp      nc,fm_bad
                ld      a,c
                call    fm_long
                call    fm_dots
                pop     bc
                ld      c,b
                ex      de,hl
                call    fm_div16
                ld      (ix + FP_GROUP),l
                ld      (ix + FP_GROUP + 1),h
                pop     af
                ld      (ix + FP_LEFT),a
                pop     hl
                ld      (ix + FP_PTR),l
                ld      (ix + FP_PTR + 1),h
                ret
fc_shut:
                ld      a,(ix + FP_GROUP)
                or      (ix + FP_GROUP + 1)
                jr      z,fc_open_bad
                xor     a
                ld      (ix + FP_GROUP),a
                ld      (ix + FP_GROUP + 1),a
                jp      fm_num          ; read before

fc_number:
                ld      bc,$0060
                call    fm_must
                add     a,13
                cp      13
                jr      nz,fc_note_have
                ld      c,a
                ld      a,(iy + FV_KIND)
                or      a
                ld      a,c
                jr      z,fc_note_have
                ld      de,1            ; N0 is a rest of one frame on the PSG
                ld      a,FQ_REST
                jp      fm_put_long
fc_note_have:
                push    af
                call    fm_duration_of  ; `=name;`, behind a variable also digits
                jr      fc_note_put
fc_note:
                ld      a,c
                sub     'A'
                ld      e,a
                ld      d,0
                ld      hl,fm_semitones
                add     hl,de
                ld      b,(hl)
                ld      a,'#'
                call    fm_next_is
                jr      z,fc_note_sharp
                ld      a,'+'
                call    fm_next_is
                jr      z,fc_note_sharp
                ld      a,'-'
                call    fm_next_is
                jr      nz,fc_note_oct
                dec     b
                jp      p,fc_note_oct
                ld      b,11            ; C- and B+ stay in their octave
                jr      fc_note_oct
fc_note_sharp:
                inc     b
                ld      a,b
                cp      12
                jr      nz,fc_note_oct
                ld      b,0
fc_note_oct:
                ld      a,(iy + FV_OCT)
                add     a,a
                add     a,(iy + FV_OCT)
                add     a,a
                add     a,a             ; * 12
                add     a,b
                inc     a
                push    af              ; [the note]
                call    fm_duration_of
fc_note_put:
                call    fm_frames       ; DE = the length
                ld      a,'&'           ; a tied note sounds to its end
                push    de
                call    fm_next_is
                pop     de
                ld      bc,0
                jr      nz,fc_note_gate
                call    fm_unread
                jr      fc_note_in
fc_note_gate:
                bit     1,(iy + FV_KIND) ; the PSG has none
                jr      nz,fc_note_in
                ld      a,(iy + FV_Q)
                cp      8
                jr      z,fc_note_in
                ld      hl,0            ; BC = DE * Q / 8, at least 1
fc_note_mul:
                add     hl,de
                dec     a
                jr      nz,fc_note_mul
                ld      b,3
fc_note_div:
                srl     h
                rr      l
                djnz    fc_note_div
                ld      b,h
                ld      c,l
                ld      a,h
                or      l
                jr      nz,fc_note_in
                inc     c
fc_note_in:
                pop     af
                or      (ix + FP_TIE)
                ld      (ix + FP_TIE),0
                di
                call    fm_put
                call    fm_put_de
                ld      d,b
                ld      e,c
                call    fm_put_de
                ei
                ret
fm_semitones:
                db      9,11,0,2,4,5,7

; The length that follows, or the one L has set; with dots. Out: DE in 64ths of
; a frame. fm_duration also makes it frames.
fm_duration_of:
                call    fm_num
                jr      c,fm_default_dots
fm_duration_num:
                ld      a,d
                or      e
                jr      z,fm_default_dots
                ld      bc,$0100 + FM_SHORTEST
                call    fm_range
                call    fm_long
                jr      fm_dots
fm_default_dots:
                call    fm_default_len
fm_dots:
                ld      h,d             ; HL = what the next dot adds
                ld      l,e
fm_dots_lp:
                srl     h
                rr      l
                push    hl
                ld      a,'.'
                call    fm_next_is
                pop     hl
                ret     nz
                ex      de,hl
                add     hl,de
                ex      de,hl
                jp      c,fm_bad
                jr      fm_dots_lp
fm_default_len:
                ld      e,(ix + FP_GROUP)
                ld      d,(ix + FP_GROUP + 1)
                ld      a,d
                or      e
                ret     nz
                ld      a,(iy + FV_L)
; DE = note 1/A in 64ths of a frame: 240 * 60 * 64 / (T * A), on 50 Hz 240 * 50 * 64.
fm_long:
                ld      e,(iy + FV_T)
                ld      d,0
                ld      hl,0
                ld      b,8
fm_long_mul:
                add     hl,hl
                rlca
                jr      nc,fm_long_no
                add     hl,de
fm_long_no:
                djnz    fm_long_mul
                ex      de,hl           ; DE = T * A
                push    ix
                push    de
                call    fm_need
                pop     de
                ld      a,(ix + FA_50HZ)
                pop     ix
                or      a
                ld      bc,240 * 60
                jr      z,fm_long_hz
                ld      bc,240 * 50
fm_long_hz:
                ld      hl,0            ; BC * 64 / DE; BC * 64 / 32 has 15 bits
                ld      a,16 + 6
fm_long_div:
                sla     c
                rl      b
                adc     hl,hl
                or      a
                sbc     hl,de
                jr      nc,fm_long_one
                add     hl,de
                jr      fm_long_next
fm_long_one:
                set     0,c
fm_long_next:
                dec     a
                jr      nz,fm_long_div
                ld      d,b
                ld      e,c
                ret

; HL = HL / C.
fm_div16:
                xor     a
                ld      b,16
fm_div16_lp:
                add     hl,hl
                rla
                cp      c
                jr      c,fm_div16_no
                sub     c
                inc     l
fm_div16_no:
                djnz    fm_div16_lp
                ret

; DE = 64ths of a frame to frames, at least 1. What is left counts for the next.
fm_frames:
                ld      l,(iy + FV_REST)
                ld      h,0
                add     hl,de
                ld      a,l
                and     63
                ld      (iy + FV_REST),a
                xor     a
                add     hl,hl
                rla
                add     hl,hl
                rla
                ld      e,h
                ld      d,a
                or      e
                ret     nz
                inc     e
                ret

;--------------------------------
; A = the bytes free in the queue. Changes AF.
fm_room:
                ld      a,(iy + FV_GET)
                sub     (iy + FV_PUT)
                jr      z,fm_room_all
                jr      nc,fm_room_nc
fm_room_all:
                add     a,(iy + FV_RSIZE)
fm_room_nc:
                dec     a
                ret

; A goes into the queue. Changes AF and HL.
fm_put:
                push    af
                ld      a,(iy + FV_PUT)
                call    fm_ring
                ld      (iy + FV_PUT),a
                pop     af
                ld      (hl),a
                ret

; The next byte of the queue, not empty, to A. Changes HL.
fm_get:
                ld      a,(iy + FV_GET)
                call    fm_ring
                ld      (iy + FV_GET),a
                ld      a,(hl)
                ret

; HL = place A in the queue, A = the next place.
fm_ring:
                ld      l,(iy + FV_RING)
                ld      h,(iy + FV_RING + 1)
                push    af
                add     a,l
                ld      l,a
                jr      nc,fm_ring_nc
                inc     h
fm_ring_nc:
                pop     af
                inc     a
                cp      (iy + FV_RSIZE)
                ret     nz
                xor     a
                ret

;--------------------------------
; The player, from H.TIMI
fm_tick:
                push    af
                call    fm_area
                jr      nc,fm_tick_end
                ld      a,(ix + FA_ON)
                or      a
                jr      z,fm_tick_end
                ld      a,(MUSICF)
                rlca
                jr      nc,fm_tick_quiet ; GICINI: a BEEP, an error, STOP
fm_tick_round:
                ld      a,(ix + FA_LIVE)
                or      a
                jr      nz,fm_tick_voices
                or      (ix + FA_PEND)
                jr      z,fm_tick_over
                dec     (ix + FA_PEND)  ; the next PLAY
                call    fm_begin
fm_tick_voices:
                ld      c,(ix + FA_COUNT)
fm_tick_lp:
                dec     c
                push    bc
                ld      b,c
                call    fm_voice_iy
                call    fm_step
                pop     bc
                inc     c
                dec     c
                jr      nz,fm_tick_lp
                ld      a,(ix + FA_LIVE)
                or      a
                jr      z,fm_tick_round
                call    fm_musicf
                jr      fm_tick_end
fm_tick_over:
                ld      (ix + FA_ON),a
                ld      (MUSICF),a
                jr      fm_tick_end
fm_tick_quiet:
                call    fm_quiet
fm_tick_end:
                pop     af
                ret

; Every voice is due.
fm_begin:
                call    fm_first
                ld      b,(ix + FA_COUNT)
                ld      (ix + FA_LIVE),b
                ld      de,FV_SIZE
fm_begin_lp:
                ld      (iy + FV_ENDED),0
                ld      (iy + FV_LEN),1
                ld      (iy + FV_LEN + 1),0
                ld      (iy + FV_GATE),0
                ld      (iy + FV_GATE + 1),0
                add     iy,de
                djnz    fm_begin_lp
                ret

; MUSICF tells which PSG voices play. The BIOS's player would read its own queues
; for them; its counters never run out.
fm_musicf:
                ld      b,(ix + FA_PSGA)
                call    fm_voice_iy
                ld      hl,$FFFF
                ld      (VCBA),hl
                ld      (VCBB),hl
                ld      (VCBC),hl
                ld      c,$80
                ld      b,1
fm_musicf_lp:
                ld      a,(iy + FV_ENDED)
                or      a
                jr      nz,fm_musicf_next
                ld      a,c
                or      b
                ld      c,a
fm_musicf_next:
                ld      de,FV_SIZE
                add     iy,de
                sla     b
                bit     3,b
                jr      z,fm_musicf_lp
                ld      a,c
                ld      (MUSICF),a
                ret

; Silence, and nothing waits. Interrupts are off.
fm_quiet:
                call    fm_area
                ret     nc
                ld      (ix + FA_ON),0
                ld      (ix + FA_PEND),0
                ld      (ix + FA_LIVE),0
                ld      c,0
                bit     7,(ix + FA_DRUM)
                call    z,fm_drum_vols
                call    fm_first
                ld      b,(ix + FA_FMS)
                inc     b
                jr      fm_quiet_next
fm_quiet_lp:
                push    bc
                call    fm_key_off
                pop     bc
                ld      de,FV_SIZE
                add     iy,de
fm_quiet_next:
                djnz    fm_quiet_lp
fm_empty:
                call    fm_first
                ld      de,FV_SIZE
                ld      b,(ix + FA_COUNT)
fm_empty_lp:
                ld      (iy + FV_GET),0
                ld      (iy + FV_PUT),0
                ld      (iy + FV_ENDED),1
                add     iy,de
                djnz    fm_empty_lp
                ret

; One frame of the voice at IY.
fm_step:
                ld      a,(iy + FV_ENDED)
                or      a
                ret     nz
                ld      l,(iy + FV_GATE)
                ld      h,(iy + FV_GATE + 1)
                ld      a,h
                or      l
                jr      z,fm_step_len
                dec     hl
                ld      (iy + FV_GATE),l
                ld      (iy + FV_GATE + 1),h
                ld      a,h
                or      l
                call    z,fm_key_off
fm_step_len:
                ld      l,(iy + FV_LEN)
                ld      h,(iy + FV_LEN + 1)
                dec     hl
                ld      (iy + FV_LEN),l
                ld      (iy + FV_LEN + 1),h
                ld      a,h
                or      l
                ret     nz
fm_step_next:
                ld      a,(iy + FV_GET)
                cp      (iy + FV_PUT)
                jr      nz,fm_step_have
                ld      (iy + FV_LEN),1 ; PLAY has not come so far yet
                ret
fm_step_have:
                call    fm_get
                or      a
                jr      z,fm_step_end
                ld      c,a
                and     $7F
                cp      FQ_REST
                jr      c,fm_step_note
                sub     FQ_REST
                add     a,a
                ld      e,a
                ld      d,0
                ld      hl,fm_codes
                add     hl,de
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jp      (hl)
fm_codes:
                dw      fq_rest,fq_wait,fq_vol,fq_atvol,fq_voice
                dw      fq_reg,fq_shape,fq_period,fq_drum,fq_accent

fm_step_end:
                ld      (iy + FV_ENDED),1
                dec     (ix + FA_LIVE)
                jp      fm_key_off

fm_step_note:
                bit     7,c
                jr      z,fm_step_new
                cp      (iy + FV_NOTE)
                jr      z,fm_step_same  ; tied to the same note: it goes on
fm_step_new:
                push    af
                bit     1,(iy + FV_KIND)
                call    z,fm_key_off    ; a PSG voice goes on without a gap
                pop     af
                ld      (iy + FV_NOTE),a
                call    fm_key_on
fm_step_same:
                call    fm_get_len
                call    fm_get
                ld      (iy + FV_GATE),a
                call    fm_get
                ld      (iy + FV_GATE + 1),a
                ret
fm_get_len:
                call    fm_get
                ld      (iy + FV_LEN),a
                call    fm_get
                ld      (iy + FV_LEN + 1),a
                ret

fq_rest:
                call    fm_key_off
fq_wait:
                jr      fm_get_len
fq_vol:
                call    fm_get
                ld      (iy + FV_VOL),a
                jp      fm_step_next
fq_atvol:
                call    fm_get
                ld      (iy + FV_ATVOL),a
                jp      fm_step_next
fq_accent:
                call    fm_get
                ld      (ix + FA_ACCENT),a
                jp      fm_step_next
fq_voice:
                call    fm_key_off
                call    fm_get
                call    fm_set_voice
                jp      fm_step_next
fq_reg:
                call    fm_get
                ld      c,a
                call    fm_get
                ld      e,a
                ld      a,c
                call    wrtopl
                sub     $30             ; a channel's voice?
                cp      9
                jr      nc,fq_reg_end
                call    fm_chan_at
                ld      (hl),e
fq_reg_end:
                jp      fm_step_next
fq_shape:
                call    fm_get
                ld      (iy + FV_VOL),a
                jp      fm_step_next
fq_period:
                call    fm_get
                ld      e,a
                ld      a,11
                call    fm_psg
                call    fm_get
                ld      e,a
                ld      a,12
                call    fm_psg
                jp      fm_step_next

; Strikes the drums.
fq_drum:
                call    fm_get
                ld      b,a             ; the drums
                call    fm_get
                ld      c,a             ; those with `!`
                push    bc
                call    fm_get_len
                pop     bc
                ld      a,b
                or      a
                ret     z
                push    bc
                call    fm_drum_vols
                pop     bc
                ld      a,b
                cpl
                and     (ix + FA_STRUCK)
                ld      e,a             ; off first
                ld      a,$0E
                call    wrtopl
                ld      a,e
                or      b
                ld      (ix + FA_STRUCK),a
                ld      e,a
                ld      a,$0E
                jp      wrtopl

; The volumes of the drums, louder those in C. Changes AF, B, DE and HL.
fm_drum_vols:
                push    iy
                ld      b,(ix + FA_DRUM)
                call    fm_voice_iy
                ld      a,(iy + FV_VOL)
                ld      b,(iy + FV_ATVOL)
                pop     iy
                call    fm_att_sum
                ld      l,a             ; without `!`
                ld      a,(ix + FA_ACCENT)
                call    fm_att_sum
                ld      h,a             ; with
                ld      b,$10           ; the bass drum
                call    fm_drum_vol
                ld      a,$36
                call    wrtopl
                ld      b,$01           ; hi-hat and snare
                call    fm_drum_vol
                ld      b,$08
                call    fm_drum_pair
                ld      a,$37
                call    wrtopl
                ld      b,$04           ; tom and cymbal
                call    fm_drum_vol
                ld      b,$02
                call    fm_drum_pair
                ld      a,$38
                jp      wrtopl
fm_drum_vol:                            ; E = drum B's
                ld      e,l
                ld      a,c
                and     b
                ret     z
                ld      e,h
                ret
fm_drum_pair:                           ; E = E * 16 + drum B's
                ld      a,e
                add     a,a
                add     a,a
                add     a,a
                add     a,a
                push    af
                call    fm_drum_vol
                pop     af
                or      e
                ld      e,a
                ret
fm_att_sum:                             ; A = A + B, at most 15
                add     a,b
                cp      16
                ret     c
                ld      a,15
                ret

;--------------------------------
; Voice A for the channels of IY, and the note's pitch.
fm_set_voice:
                ld      b,(iy + FV_CHANS)
                ld      c,(iy + FV_CHAN)
fm_set_voice_lp:
                push    bc
                push    af
                call    fm_set_chan
                pop     af
                pop     bc
                inc     c
                djnz    fm_set_voice_lp
                jp      fm_put_pitch

; Voice A for channel C. Changes AF, DE and HL.
fm_set_chan:
                ld      e,a
                push    bc
                call    fm_cents
                push    hl
                call    fm_voice_inst
                ld      b,a
                ld      a,c
                call    fm_chan_at
                ld      a,(hl)
                and     $0F
                or      b
                ld      (hl),a
                ld      a,b
                pop     hl
                or      a
                jr      nz,fm_set_shift
                ld      a,e
                cp      63
                jr      z,fm_set_user
                push    hl
                call    voice_rom
                pop     hl
                jr      fm_set_shift
fm_set_user:
                xor     a
                ld      e,(ix + FA_USER + UV_OP)
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_CAR)
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_OP + 1)
                call    wrtopl
                ld      a,(ix + FA_USER + UV_WAVE)
                and     $18
                ld      e,a
                ld      a,(ix + FA_USER + UV_CAR + 1)
                and     $C0
                or      e
                ld      e,a
                ld      a,(ix + FA_USER + UV_FEED)
                rrca
                and     7
                or      e
                ld      e,a
                ld      a,3
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_OP + 2)
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_CAR + 2)
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_OP + 3)
                call    wrtopl
                inc     a
                ld      e,(ix + FA_USER + UV_CAR + 3)
                call    wrtopl
                ld      l,(ix + FA_USER + UV_TRANS)
                ld      h,(ix + FA_USER + UV_TRANS + 1)
fm_set_shift:                           ; HL = the cents
                ex      de,hl
                pop     bc
                ld      a,c
                call    fm_chan_at
                push    hl
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                pop     hl
                ld      e,(hl)
                ld      a,$30
                add     a,c
                jp      wrtopl

; HL = channel A's place in the work area. Changes AF.
fm_chan_at:
                push    de
                ld      e,a
                add     a,a
                add     a,a
                add     a,e
                add     a,FA_CHANS
                ld      e,a
                ld      d,0
                push    ix
                pop     hl
                add     hl,de
                pop     de
                ret

; Calls DE for every channel of IY: C = the channel, HL = its place.
fm_chans:
                ld      b,(iy + FV_CHANS)
                ld      c,(iy + FV_CHAN)
fm_chans_lp:
                push    bc
                push    de
                ld      a,c
                call    fm_chan_at
                call    fm_chans_de
                pop     de
                pop     bc
                inc     c
                djnz    fm_chans_lp
                ret
fm_chans_de:
                push    de
                ret

; The note's pitch to the chip, without the key.
fm_put_pitch:
                ld      de,fm_pitch_chan
                jr      fm_chans
fm_pitch_chan:
                push    hl
                inc     hl
                ld      a,(hl)
                ld      (iy + FV_SHIFT),a
                inc     hl
                ld      a,(hl)
                ld      (iy + FV_SHIFT + 1),a
                push    bc
                call    fm_tone
                pop     bc
                pop     hl
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),d
                inc     hl
                ld      (hl),e
                ld      a,$10
                add     a,c
                call    wrtopl
                ld      e,d
                add     a,$10
                jp      wrtopl

; The note goes on.
fm_key_on:
                ld      a,(iy + FV_KIND)
                or      a
                jr      nz,fm_psg_on
                call    fm_put_pitch
                ld      de,fm_key_on_chan
                jr      fm_chans
fm_key_on_chan:
                ld      a,(iy + FV_VOL)
                ld      b,(iy + FV_ATVOL)
                call    fm_att_sum
                ld      e,a
                ld      a,(hl)
                and     $F0
                or      e
                ld      (hl),a
                ld      e,a
                ld      a,$30
                add     a,c
                call    wrtopl
                call    fm_key_reg
                set     4,e
                jp      wrtopl

; The sound of IY ends.
fm_key_off:
                ld      a,(iy + FV_KIND)
                or      a
                jr      nz,fm_psg_off
                ld      de,fm_key_off_chan
                jr      fm_chans
fm_key_off_chan:
                call    fm_key_reg
                jp      wrtopl
fm_key_reg:                             ; A = channel C's key register, E = it without the key
                inc     hl
                inc     hl
                inc     hl
                ld      e,(hl)
                ld      a,$20
                add     a,c
                ret
fm_psg_off:
                dec     a
                ret     z               ; the drums end by themselves
                ld      e,0
                jr      fm_psg_vol

fm_psg_on:
                ld      e,(iy + FV_VOL)
                call    fm_psg_vol
                bit     4,e
                ld      a,13
                call    nz,fm_psg
                ld      a,(iy + FV_NOTE)
                sub     13
                ld      b,-1
fm_psg_oct:
                inc     b
                sub     12
                jr      nc,fm_psg_oct
                add     a,12
                add     a,a
                ld      e,a
                ld      d,0
                ld      hl,fm_periods
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     b
                jr      fm_psg_half
fm_psg_down:
                srl     d
                rr      e
fm_psg_half:
                djnz    fm_psg_down
                jr      nc,fm_psg_tone  ; rounded
                inc     de
fm_psg_tone:
                ld      a,(iy + FV_CHAN)
                add     a,a
                call    fm_psg
                inc     a
                ld      e,d
fm_psg:                                 ; PSG register A := E
                out     (PSG_REGS),a
                push    af
                ld      a,e
                out     (PSG_DATA),a
                pop     af
                ret
fm_psg_vol:
                ld      a,(iy + FV_CHAN)
                add     a,8
                jr      fm_psg

;--------------------------------
; The pitch of IY's note: E = the low byte, D = the octave and the high bit, as
; register $20 has them. Changes AF, BC and HL.
;
; In cents: the note with the voice's semitones, the tuning, the pitch and the
; transposition. Every 32 cents of an octave are in a table, between them it is
; a straight line.
fm_tone:
                ld      a,(iy + FV_NOTE)
                dec     a
                push    af
                add     a,40            ; not below 0
                ld      l,a
                ld      h,0
                ld      d,h
                ld      e,l
                add     hl,hl
                add     hl,de           ; * 3
                add     hl,hl
                add     hl,hl
                add     hl,hl
                add     hl,de           ; * 25
                add     hl,hl
                add     hl,hl
                ld      e,(ix + FA_TRANS)
                ld      d,(ix + FA_TRANS + 1)
                add     hl,de
                ld      e,(iy + FV_SHIFT)
                ld      d,(iy + FV_SHIFT + 1)
                add     hl,de
                ld      de,-4000
                add     hl,de
                ld      a,(ix + FA_PITCH)
                call    fm_tone_add
                pop     af
fm_tone_name:
                sub     12
                jr      nc,fm_tone_name
                add     a,12
                push    hl
                ld      c,a
                ld      a,(ix + FA_TEMPER)
                ld      l,a
                ld      h,0
                ld      b,h
                add     hl,hl
                add     hl,hl
                ld      d,h
                ld      e,l
                add     hl,hl
                add     hl,de           ; * 12
                add     hl,bc
                ld      bc,fm_tunings
                add     hl,bc
                ld      a,(hl)
                pop     hl
                call    fm_tone_add
                ld      de,1200
fm_tone_low:
                bit     7,h
                jr      z,fm_tone_oct
                add     hl,de
                jr      fm_tone_low
fm_tone_oct:
                ld      b,-3            ; B = the chip's octave
fm_tone_oct_lp:
                inc     b
                or      a
                sbc     hl,de
                jr      nc,fm_tone_oct_lp
                add     hl,de
                ld      a,l
                and     31
                push    af
                ld      a,l             ; HL / 32 * 2 (HL < 1200)
                srl     h
                rra
                srl     h
                rra
                srl     h
                rra
                srl     h
                rra
                and     $FE
                ld      e,a
                ld      d,0
                ld      hl,fm_tones
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                or      a
                sbc     hl,de
                pop     af              ; HL = the step * A / 32
                push    de
                ex      de,hl
                ld      hl,0
                add     a,a
                add     a,a
                add     a,a
                ld      c,5
fm_tone_mul:
                add     hl,hl
                add     a,a
                jr      nc,fm_tone_mul_no
                add     hl,de
fm_tone_mul_no:
                dec     c
                jr      nz,fm_tone_mul
                ld      c,5
fm_tone_div:
                srl     h
                rr      l
                dec     c
                jr      nz,fm_tone_div
                pop     de
                add     hl,de
                ld      a,h
                cp      508 / 4         ; from G on an octave up, half the number
                jr      c,fm_tone_down
                srl     h
                rr      l
                inc     b
fm_tone_down:
                bit     7,b
                jr      z,fm_tone_top
                srl     h
                rr      l
                inc     b
                jr      fm_tone_down
fm_tone_top:
                ld      a,b
                cp      8
                jr      c,fm_tone_put
                ld      b,7
fm_tone_put:
                ld      de,17
                add     hl,de
                add     hl,hl           ; / 64: H and the carry of two shifts
                ld      a,0
                rla
                add     hl,hl
                rla
                ld      e,h
                and     1
                ld      d,a
                ld      a,b
                add     a,a
                or      d
                ld      d,a
                ret
fm_tone_add:                            ; HL := HL + A, with its sign
                ld      e,a
                add     a,a
                sbc     a,a
                ld      d,a
                add     hl,de
                ret

; An octave from C in steps of 32 cents, times 64.
fm_tones:
                dw      22072,22484,22903,23331,23766,24209,24661,25121,25590
                dw      26067,26553,27049,27553,28067,28591,29124,29668,30221
                dw      30785,31359,31944,32540,33147,33766,34396,35037,35691
                dw      36357,37035,37726,38430,39147,39877,40621,41379,42151
                dw      42937,43738,44554

; 440 Hz and 410 to 459, in cents.
fm_pitches:
                db      -122,-118,-114,-110,-105,-101,-97,-93,-89,-85,-81,-76
                db      -72,-68,-64,-60,-56,-52,-48,-44,-40,-36,-32,-28
                db      -24,-20,-16,-12,-8,-4,0,4,8,12,16,20
                db      23,27,31,35,39,43,47,50,54,58,62,66
                db      69,73

; The 22 tunings: cents from the equal one (9), C to B.
fm_tunings:
                db      -6,7,-2,-11,1,-7,4,0,7,0,-9,2
                db      10,-13,3,20,-4,13,-8,3,-13,0,14,-5
                db      10,2,3,3,1,9,0,3,1,0,3,2
                db      10,2,3,3,1,9,0,3,1,0,3,0
                db      0,-4,3,0,-4,2,0,0,-7,0,0,0
                db      10,0,3,3,-4,6,0,3,1,0,3,0
                db      10,0,3,3,1,6,0,3,1,0,3,2
                db      5,0,0,3,0,6,-1,3,1,0,3,0
                db      10,0,3,16,-4,13,-4,3,0,0,14,-5
                db      0,0,0,0,0,0,0,0,0,0,0,0
                db      15,-13,17,32,1,13,-15,16,-7,0,31,2
                db      -47,-13,0,-32,-20,-49,-15,-45,-32,0,-26,-15
                db      15,26,-2,7,-20,13,-15,0,26,0,9,-15
                db      15,-13,-2,-32,1,-26,-15,16,-7,0,-26,2
                db      15,26,-2,32,1,13,46,16,26,0,31,44
                db      -6,-32,-2,-32,-20,13,-15,0,-32,0,9,-15
                db      -47,-13,-43,-32,1,-26,-15,-45,-7,0,-26,-15
                db      15,-13,-2,32,1,13,-15,16,26,0,9,-15
                db      -27,-13,17,-11,1,-26,4,16,-7,0,-26,2
                db      15,49,17,32,1,35,46,16,26,0,31,2
                db      15,-13,-2,-32,1,13,-15,0,-32,0,-26,-15
                db      15,26,-2,32,45,13,25,0,26,0,9,44

; The PSG's periods of octave 1.
fm_periods:
                dw      $0D5D,$0C9C,$0BE7,$0B3C,$0A9B,$0A02
                dw      $0973,$08EB,$086B,$07F2,$0780,$0714

; The voices that are the chip's own, * 16.
fm_chip:
                db      $30,0,$10,$40,$50,$60,$70,0,0,$80,$20,0,$F0,0,$B0,0
                db      $C0,0,0,0,0,0,0,$D0,$A0,0,0,0,0,0,0,0
                db      0,$E0,0,0,0,0,0,0,0,0,0,0,0,0,0,0
                db      $90,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0

; The semitones a voice is played higher, as on the references. The carrier's
; multiple in `voices` goes with it, so that a voice sounds as the note says.
fm_shifts:
                db      0,12,0,0,0,0,0,0,0,0,0,-7,0,-19,0,0
                db      0,0,-12,-24,12,0,0,0,0,-12,12,-31,-12,24,0,-12
                db      0,0,-19,0,12,12,12,-19,0,-19,-19,12,0,12,-12,-12
                db      0,-19,-12,0,0,0,-12,-12,-12,-24,48,36,0,36,-24,0
