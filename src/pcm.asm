; The turbo R's PCM calls, in the sub-ROM: the main ROM's PCMPLY and PCMREC
; come here through EXTROM, with the R800 running (turbor.asm).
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

PCM_RECORDS:    equ     $0C
PCM_PERIOD:     equ     $1049           ; one display line, 228/14 of those, times 256

; In both calls IX is AF at entry, IYH 0 to play or else PCM_CTRL while
; it holds the input, HL the address (with E the bits above it in VRAM), D:BC the
; length left, HL' the time of the next sample and DE' the time between two, both
; in SYSTIMER counts times 256.

;--------------------------------
; $0186 PCMPLY
; Function : Plays sound through the PCM
; Input    : A  - bits 1-0: 0: 15.75 kHz, 1: 7.875, 2: 5.25, 3: 3.9375 kHz;
;                 bit 7: the data is in VRAM
;            HL - address; in VRAM bit 0 of E is its bit 16
;            BC - length; in VRAM D is its bits 23-16
; Output   : A  - 0, carry clear: played; 2, carry set: STOP was pressed
;            HL - the address after the last byte played (with E in VRAM)
;            BC - the length left (with D in VRAM); interrupts on
; Registers: All, but DE is kept for data in RAM
; Remark   : A byte $00 and the byte n after it are n samples of silence, 256
;            for n = 0. The Z80 hands the work to the R800.
pcmply:
                push    af
                pop     ix
                ld      a,ixh
                rlca
                jr      c,pcmply_start
                push    de
                call    pcmply_start
                pop     de
                ret
pcmply_start:
                ld      iyh,0
                ld      a,PCM_PLAYS
                call    pcm_start
pcmply_next:
                call    pcm_more
                jr      z,pcmply_end
                call    pcm_fetch
                or      a
                jr      z,pcmply_silence
                call    pcm_wait
                out     (PCM_DATA),a
                jr      pcmply_next
pcmply_silence:
                call    pcm_left
                jr      z,pcmply_end    ; no count left: nothing to play
                call    pcm_fetch
                ld      iyl,a
pcmply_silent:
                call    pcm_wait
                ld      a,$80
                out     (PCM_DATA),a
                dec     iyl
                jr      nz,pcmply_silent
                jr      pcmply_next
pcmply_end:
                call    pcm_wait        ; the last sample's own time
                jr      pcm_end

; Z when no length is left; does not return when STOP is down, with or without
; CTRL.
; Output : A = 0 with Z; carry clear
pcm_more:
                in      a,(KBD_STAT)
                and     $10
                jr      z,pcm_stopped
pcm_left:
                ld      a,b
                or      c
                or      d
                ret
pcm_stopped:
                inc     sp              ; drop pcm_more's return address
                inc     sp
                ld      a,2
                scf
; The end of both calls, with their A and F, but bits 5 and 3 of F as at entry.
pcm_end:
                push    af
                call    pcm_idle
                xor     a               ; back to the first 16 KB of VRAM
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                ex      (sp),hl
                ld      a,ixl           ; F at entry
                and     $28
                or      l
                ld      l,a
                ex      (sp),hl
                pop     af
                ei
                ret

; Silence, with the sound switched on: how the PCM is left after a call, as at
; start-up. PCM_CTRL's bit 1 is the switch; the FS-A1GT and FS-A1ST set it too.
; Changes: AF
pcm_idle:
                ld      a,$80
                out     (PCM_DATA),a
                ld      a,PCM_PLAYS
                out     (PCM_CTRL),a
                ret

; Sets PCM_CTRL to A, the pace, the key row of STOP and the VRAM address, or
; D = 0 for data in RAM. Interrupts are off from here on.
; Changes: AF, D, BC', DE', HL'
pcm_start:
                di
                out     (PCM_CTRL),a
                ld      a,$80
                out     (PCM_DATA),a
                ld      a,ixh
                exx
                and     3
                ld      b,a
                inc     b
                ld      hl,0
                ld      de,PCM_PERIOD
pcm_start_step:
                add     hl,de
                djnz    pcm_start_step
                ex      de,hl
                in      a,(SYSTIMER)
                ld      h,a
                exx
                in      a,(GIO_REGS)
                and     $F0
                or      7
                out     (GIO_REGS),a
                ld      a,ixh
                rlca
                jr      c,pcm_vram
                ld      d,0
                ret

; Points the VDP at E:HL, to write when IYH is not 0.
; Changes: AF
pcm_vram:
                push    hl
                ld      a,e
                add     hl,hl
                adc     a,a
                add     hl,hl
                adc     a,a             ; the address's bits 14 and up
                pop     hl
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                ld      a,l
                out     (VDP_ADDR),a
                ld      a,iyh           ; $00, $18 or $1C: bits 7-6 become 00 or 01
                add     a,a
                add     a,a
                xor     h
                and     $C0
                xor     h
                out     (VDP_ADDR),a
                ret

; Waits for the next sample's time.
; Changes: F, HL'
pcm_wait:
                push    af
                exx
                add     hl,de
pcm_wait_loop:
                in      a,(SYSTIMER)
                sub     h
                jp      m,pcm_wait_loop
                exx
                pop     af
                ret

; A := the byte at the address, which moves on; the length goes down.
pcm_fetch:
                inc     ixh
                dec     ixh
                jp      m,pcm_fetch_vram
                ld      a,(hl)
                jr      pcm_step_ram
pcm_fetch_vram:
                in      a,(VDP_DATA)
                push    af
                call    pcm_step
                pop     af
                ret

; Stores the run of IYL samples of silence; one sample is stored as it is.
pcmrec_put_run:
                ld      a,iyl
                dec     a
                ld      a,$80
                jr      z,pcm_store
                xor     a
                call    pcm_store
                ld      a,iyl
; Stores A at the address, which moves on; the length goes down.
pcm_store:
                inc     ixh
                dec     ixh
                jp      m,pcm_store_vram
                ld      (hl),a
pcm_step_ram:
                inc     hl
                dec     bc
                ret
pcm_store_vram:
                out     (VDP_DATA),a
pcm_step:
                inc     l
                jr      nz,pcm_step_len
                inc     h
                ld      a,h
                and     $3F
                jr      nz,pcm_step_len
                or      h               ; the VDP does not carry past 16 KB in
                jr      nz,pcm_step_16k ; every screen mode
                inc     e
pcm_step_16k:
                call    pcm_vram
pcm_step_len:
                ld      a,b
                or      c
                jr      nz,pcm_step_low
                dec     d
pcm_step_low:
                dec     bc
                ret

;--------------------------------
; $0189 PCMREC
; Function : Records sound from the PCM's input
; Input    : A  - bits 1-0: the rate, as for PCMPLY; 0 needs DRAM mode
;                 bit 2: silence is stored as $00 and its length
;                 bits 6-3: 1-15: wait for a sample 8 times that from $80
;                 bit 7: store in VRAM
;            HL, BC, D, E - as for PCMPLY
; Output   : A  - 0, carry clear: recorded; 1, carry set: rate 0 without DRAM
;                 mode; 2, carry set: STOP was pressed
;            HL, BC, D, E - as for PCMPLY
; Registers: All
; Remark   : A sample $00 is stored as $01: $00 starts a run of silence. A run
;            is 2 to 256 samples of $80 (stored as 0).
pcmrec:
                push    af
                pop     ix
                ld      iyh,$18
                ld      a,PCM_RECORDS
                call    pcm_start
                ld      a,ixh
                and     3
                jr      nz,pcmrec_ok
                ld      a,6             ; the S1990's register for the CPU
                out     (S1990_REG),a
                in      a,(S1990_DATA)
                and     $60             ; $40: ROM mode, $00: DRAM mode
                rlca
                rlca
                jp      c,pcm_end       ; ROM mode: A = 1
pcmrec_ok:
                ld      iyl,4           ; four samples for the input to settle
pcmrec_settle:
                call    pcm_sample
                dec     iyl
                jr      nz,pcmrec_settle
                call    pcm_more
                ld      iyh,$1C         ; and one with the filter on
                call    pcm_sample
                ld      a,ixh
                and     $78
                jr      z,pcmrec_next
                ld      iyl,a           ; the threshold
pcmrec_quiet:
                call    pcm_more
                call    pcm_sample
                push    af
                sub     $80
                jr      nc,pcmrec_level
                neg
pcmrec_level:
                cp      iyl
                jr      nc,pcmrec_loud
                pop     af
                jr      pcmrec_quiet
pcmrec_loud:
                pop     af
                jr      pcmrec_have

pcmrec_run:
                ld      iyl,1           ; the length of the run
pcmrec_silent:
                in      a,(KBD_STAT)
                and     $10
                jr      z,pcmrec_run_full ; STOP: pcmrec_next ends the call
                call    pcm_sample
                cp      $80
                jr      nz,pcmrec_run_end
                inc     iyl
                jr      nz,pcmrec_silent
pcmrec_run_full:
                call    pcmrec_put_run
pcmrec_next:
                call    pcm_more
                jp      z,pcm_end
                call    pcm_sample
pcmrec_have:
                cp      $80
                jr      nz,pcmrec_put
                ld      a,ixh
                and     4
                jr      z,pcmrec_put_80
                ld      a,b             ; a run needs room for two bytes
                or      d
                jr      nz,pcmrec_run
                ld      a,c
                dec     a
                jr      nz,pcmrec_run
pcmrec_put_80:
                ld      a,$80
pcmrec_put:
                call    pcm_store
                jr      pcmrec_next
pcmrec_run_end:
                ex      af,af'
                call    pcmrec_put_run
                call    pcm_left
                jp      z,pcm_end
                ex      af,af'
                jr      pcmrec_put

; Waits for its time, then measures the input by trying the bits from high to
; low. At the fastest rate there is just enough time for this.
; Output : A - the sample, 1-255
; Changes: F, BC', HL'
pcm_sample:
                exx
                add     hl,de
pcm_sample_wait:
                in      a,(SYSTIMER)
                sub     h
                jp      m,pcm_sample_wait
                ld      a,iyh
                out     (PCM_CTRL),a
                xor     a               ; A = the level, B = the bit tried
                ld      bc,$8000 + PCM_CTRL
pcm_sample_bit:
                or      b
                out     (PCM_DATA),a
                db      $ED,$70         ; in f,(c): the sign is the comparator
                jp      m,pcm_sample_keep
                xor     b
pcm_sample_keep:
                srl     b
                jr      nc,pcm_sample_bit
                ld      b,a
                ld      a,iyh
                and     $EF
                out     (PCM_CTRL),a
                ld      a,b
                exx
                or      a
                ret     nz
                inc     a
                ret

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
