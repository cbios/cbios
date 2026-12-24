; C-BIOS: what only the MSX turbo R has: its two CPUs and its PCM sound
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

; The S1990 chip runs one CPU at a time; its register 6 picks which. The other
; one stands still and goes on after its own last instruction when it is picked
; again; the first time after power-on that is address $0000. The two share no
; registers, so CHGCPU leaves them on the stack and the stack pointer in
; CHGCPU_SP.
S1990_REG:      equ     $E4             ; register number
S1990_DATA:     equ     $E5
S1990_CPU:      equ     6               ; the register that picks the CPU
CPU_Z80:        equ     $60
CPU_R800:       equ     $40             ; R800, ROM mode
CPU_DRAM:       equ     $00             ; R800, DRAM mode
PAUSE_LED:      equ     $A7             ; bit 7: the turbo LED
CHGCPU_LED:     equ     CASPRV          ; the last byte written to it;
                                        ; bit 1: the Z80 runs
CHGCPU_SP:      equ     $FFFD           ; the stack pointer while CPUs change

BOOT_SP:        equ     $F0A0           ; the start-up's stack
BOOT_FRAME:     equ     BOOT_SP - 24    ; chgcpu_out's 11 words and a return

;--------------------------------
; The start of the start-up, on either CPU and without RAM: at power-on nothing
; is mapped yet. It ends on the Z80, with the R800 standing at chgcpu_out.
; At power-on the R800 starts at $0000 and comes through cpu_start_r800 by
; itself. After a jump to $0000 it stands there already and gets
; there through the frame; RAM is in page 3 then.
cpu_start:
                ld      hl,0            ; I = 0, carry clear: interrupts stay off
                ld      (BOOT_FRAME),hl
                ld      hl,BOOT_FRAME
                ld      (CHGCPU_SP),hl
                ld      a,S1990_CPU
                out     (S1990_REG),a
                in      a,(S1990_DATA)
                and     $20
                jr      z,cpu_start_r800
                ld      hl,cpu_start_r800
                ld      (BOOT_SP - 2),hl
                ld      a,CPU_R800
                out     (S1990_DATA),a
                jp      chkram_z80      ; the Z80 goes on here
cpu_start_r800:
                ld      hl,chkram_z80
                ld      (BOOT_SP - 2),hl
                ld      a,CPU_Z80
                jp      chgcpu_out

;--------------------------------
; The start-up, once the work area is clear.
cpu_init:
                ld      a,$02           ; the Z80 runs, the turbo LED is off
                ld      (CHGCPU_LED),a
                out     (PAUSE_LED),a
                ld      a,$A0           ; soft boot; bit 5 stays 1 from here on
                out     (SYSFLAGS),a
                ld      a,(EXPTBL)
                ld      (MAINSLOT),a
                                        ; and on into dram_copy

; In DRAM mode the last 64 KB of RAM takes the place of the main ROM and of
; slot 3-1's pages 0 and 1 (the sub-ROM and what follows it), so they are
; copied there. The copying runs in RAM, as it switches page 0 away.
dram_copy:
                ld      hl,dram_copy_ram
                ld      de,BUF
                ld      bc,dram_copy_end - dram_copy_ram
                ldir
                jp      BUF
dram_copy_ram:
                ld      a,$05           ; slot 3: 3-1 in pages 0 and 1
                ld      (SSL_REGS),a
                ld      a,$FC           ; the fourth segment from the end
                ld      h,b
                ld      l,b
dram_copy_lp:
                out     (MAP_REG3),a
                cp      $FE
                jr      c,dram_copy_main
                ld      c,a
                ld      a,$FF           ; slot 3 in all pages
                out     (PSL_STAT),a
                ld      a,c
dram_copy_main:
                ld      de,$8000
                ld      bc,$4000
                ldir
                res     7,h             ; after page 1, page 0 again
                inc     a
                jr      nz,dram_copy_lp
                ld      (SSL_REGS),a    ; back to how chkram left them
                inc     a
                out     (MAP_REG3),a
                ld      a,$F0
                out     (PSL_STAT),a
                ret
dram_copy_end:

;--------------------------------
; $0180 CHGCPU
; Function : Changes the CPU
; Input    : A  - 0: Z80, 1: R800 in ROM mode, 2: R800 in DRAM mode;
;                 bit 7: the turbo LED follows (on for the R800)
; Output   : None; interrupts on. Another A changes nothing.
; Registers: None
; Remark   : Port $A7 cannot be read back: CHGCPU_LED keeps what it holds.
chgcpu:
                push    af
                push    bc
                ld      c,a
                and     $7F
                cp      3
                jr      nc,chgcpu_end
                di
                push    de
                push    hl
                push    ix
                push    iy
                ex      af,af'
                push    af
                exx
                push    bc
                push    de
                push    hl
                exx
                ld      a,i
                scf                     ; interrupts on at the end
                push    af
                ld      (CHGCPU_SP),sp
                ld      de,$0200 + CPU_Z80 ; D = bits 7 and 1 of the LED's byte
                ld      a,c
                and     $7F
                sub     1
                jr      c,chgcpu_led    ; 0
                ld      de,$8000 + CPU_R800
                jr      z,chgcpu_led    ; 1
                ld      e,CPU_DRAM
chgcpu_led:
                ld      a,c
                and     $80
                xor     $FD
                ld      c,a             ; the bits to keep
                ld      hl,CHGCPU_LED
                ld      a,(hl)
                xor     d
                and     c
                xor     d
                ld      (hl),a
                out     (PAUSE_LED),a
                ld      a,S1990_CPU
                out     (S1990_REG),a
                ld      a,e
chgcpu_out:
                out     (S1990_DATA),a
; The other CPU goes on here, or this one when it was picked already.
                ld      sp,(CHGCPU_SP)
                in      a,(S1990_DATA)
                and     $20
                jr      z,chgcpu_regs   ; the R800 runs
                ld      a,CPU_Z80       ; the Z80 confirms itself
                out     (S1990_DATA),a
chgcpu_regs:
                im      1
                pop     af
                ld      i,a
                jr      nc,chgcpu_pop
                ei
chgcpu_pop:
                pop     hl
                pop     de
                pop     bc
                exx
                pop     af
                ex      af,af'
                pop     iy
                pop     ix
                pop     hl
                pop     de
chgcpu_end:
                pop     bc
                pop     af
                ret

;--------------------------------
; $0183 GETCPU
; Function : Tells which CPU runs
; Input    : None
; Output   : A  - 0: Z80, 1: R800 in ROM mode, 2: R800 in DRAM mode
;            CF - clear only in DRAM mode; ZF clear
; Registers: AF
getcpu:
                ld      a,S1990_CPU
                out     (S1990_REG),a
                in      a,(S1990_DATA)
                and     $60
                rlca
                rlca
                rlca
                xor     3               ; 0, 1 or 3
                cp      3
                ret     nz
                dec     a
                ret

; The PCM's ports. PCM_DATA is the D/A converter, $80 for silence. PCM_CTRL:
; bits 1-0: sound out; bit 2: filter; bit 3: input on; bit 4: hold the input;
; reading bit 7: the input is at or above the D/A converter's level.
PCM_DATA:       equ     $A4
PCM_CTRL:       equ     $A5
PCM_PLAYS:      equ     $03
PCM_RECORDS:    equ     $0C
PCM_PERIOD:     equ     $1049           ; one display line, 228/14 of those, times 256

; In both calls IXH is A at entry, IYH 0 to play or else PCM_CTRL while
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
; Registers: All
; Remark   : A byte $00 and the byte n after it are n samples of silence, 256
;            for n = 0. The Z80 hands the work to the R800.
pcmply:
                call    pcm_r800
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
; The end of both calls, with their A and carry.
pcm_end:
                push    af
                ld      a,$80
                out     (PCM_DATA),a
                ld      a,PCM_PLAYS
                out     (PCM_CTRL),a
                xor     a               ; back to the first 16 KB of VRAM
                out     (VDP_ADDR),a
                ld      a,$8E
                out     (VDP_ADDR),a
                pop     af
                ei
                ret

; Runs the rest of the call on the R800, and goes back to the Z80 after it if
; that called.
; Output : IXH - A at entry
; Changes: AF, IY
pcm_r800:
                push    af
                pop     ix
                call    getcpu
                or      a
                ret     nz
                inc     a
                call    chgcpu
                pop     iy
                call    pcm_jump
                push    af
                xor     a
                call    chgcpu
                pop     af
                ret
pcm_jump:
                jp      (iy)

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
                call    pcm_r800
                ld      iyh,$18
                ld      a,PCM_RECORDS
                call    pcm_start
                ld      a,ixh
                and     3
                jr      nz,pcmrec_ok
                call    getcpu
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

;--------------------------------
; The calls for hardware a turbo R does not have.
; $00DE GTPDL: A = $00, the other registers kept.
gtpdl:
                xor     a
                ret

; $00E1 TAPION, $00E4 TAPIN, $00E7 TAPIOF, $00EA TAPOON, $00ED TAPOUT and
; $00F0 TAPOOF: the carry set for an error, the other registers kept.
; $00F3 STMOTR: nothing changes.
tapion:
tapin:
tapiof:
tapoon:
tapout:
tapoof:
                scf
stmotr:
                ret

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
