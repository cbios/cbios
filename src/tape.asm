; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; The cassette routines: TAPION, TAPIN, TAPIOF, TAPOON, TAPOUT, TAPOOF, STMOTR.
;
; Taken over from zerobas (tape/tape.asm), where they were written as a
; clean-room implementation against a Philips VG-8020 as a black box, with
; every constant derived from the documented format and the Z80 clock and
; tuned until recordings round-tripped; see zerobas's tape/PROVENANCE.md.
;
; MSX cassette signal (FSK): a '0' bit is one cycle of the low tone, a '1'
; bit two cycles of the high tone (1200 / 2400 Hz at 1200 baud; at 2400 baud
; both an octave higher). A byte is a start bit (0), 8 data bits LSB first and
; stop bits (1). A block starts with a leader: a long run of the high tone.
;
; Writing: CAS-out is PPI port C bit 5, toggled through the PPI's bit set/reset
; mode in timed loops. The rate is the one in the current speed (LOW_), which
; the boot sets to 1200 baud from CS120; 2400 baud when it holds CS240's.
;
; Reading: CAS-in is PSG register 14 bit 7. The reader is not told the baud:
; TAPION measures the leader's half-period and derives the threshold (LOWLIM)
; between a short half (high tone) and a long one (low tone). That works at
; 1200 and 2400 baud, and at the 3744 baud openMSX plays a .cas file at.

CASIN_R14:      equ     14              ; PSG register holding CAS-in in bit 7
MOTOR_ON:       equ     $08             ; PPI bit set/reset: port C bit 4 := 0
MOTOR_OFF:      equ     $09             ; PPI bit set/reset: port C bit 4 := 1

; TAPION's lock: skip CAS_SKIP edges, then average CAS_RUNLEN leader halves
; into LOWLIM (the >>4 below depends on 16), then check that CAS_VERIFY more
; halves are leader too.
; CAS_SKIP is long on purpose: a program's last bytes (CSAVE ends with seven
; $00 bytes) leave about 180 halves of carrier without a gap. A lock that needs
; 256 + 16 unbroken halves cannot complete inside them; it meets the silence
; after them and locks on the real leader (8000 halves or more).
CAS_SKIP:       equ     256
CAS_RUNLEN:     equ     16
CAS_VERIFY:     equ     128

CASW_1:         equ     $0B             ; PPI bit set/reset: port C bit 5 := 1
CASW_0:         equ     $0A             ; PPI bit set/reset: port C bit 5 := 0
CASBAUD:        equ     WINWID          ; the write rate for this session, set by
                                        ; TAPOON: 0 = 1200, $FF = 2400 (WINWID is
                                        ; a read cell, idle while writing)

; The half-period counts of the written tones, in djnz iterations of 14 T (with
; the M1 wait), solved from the originals' own waveform: every write to the PPI
; with its time, on four originals and on this code.
;   A cycle is low first, then high, and ends with the line going low again. So
; whatever runs between two cycles is part of the next one's low half, and what
; the caller of TAPOUT does between two bytes is part of the start bit's: a
; long half, which may be longer still. The originals do the same; with the
; halves the other way round they cannot read the tape.
;   The counts below are what has gone by when a low half's own wait begins.
; Evidence: evidence/tapecycle_probe.out, evidence/tapewave_probe.out.
CAS_HHALF:      equ     52              ; 1200 baud, high tone (2400 Hz)
CAS_LHALF:      equ     105             ; 1200 baud, low tone (1200 Hz)
CAS_HHALF24:    equ     25              ; 2400 baud, high tone (4800 Hz)
CAS_LHALF24:    equ     51              ; 2400 baud, low tone (2400 Hz)
CAS_LEADT:      equ     5               ; from one cycle of the leader to the next
CAS_CYCT:       equ     3               ; to the next cycle of the same bit
CAS_BITT:       equ     11              ; to a data bit or the stop bits
CAS_BYTET:      equ     33              ; to a start bit, for a quick caller

;--------------------------------
; $00F3 STMOTR
; Function : Switches the cassette motor (PPI port C bit 4, 0 = on) through
;            the PPI's bit set/reset mode
; Input    : A - 0: stop; bit 7 set: toggle; otherwise: start
; Output   : A - the PPI command left behind: $08 running, $09 stopped
;            F - $54 when it ends stopped, $10 when a toggle starts it, else
;                the flags AND A gives on the input
; Registers: AF (BC, DE, HL kept)
        IF VDP != TMS99X8
stmotr_off:
                ld      a,MOTOR_OFF
                jr      stmotr_out
; $289F DECDIV, the math pack's: DAC := DAC / ARG, both doubles. A disk ROM calls it. Evidence: evidence/dbldiv_probe.py.
                ds      $289F - $
                call    dac_dbl
                jp      fp_div
        ENDIF
stmotr:
                and     a               ; Z for 0; the flags of a start
                jr      z,stmotr_off
                jp      p,stmotr_on     ; bit 7 clear: start
                in      a,(GIO_REGS)    ; bit 7 set: toggle
                and     $10             ; Z: running, stop ($54); else start ($10)
                jr      z,stmotr_off
stmotr_on:                              ; the toggle falls through to here
                ld      a,MOTOR_ON
stmotr_out:
                out     (PPI_REGS),a
                ret
        IF VDP = TMS99X8
stmotr_off:
                ld      a,MOTOR_OFF
                jr      stmotr_out
        ENDIF

;--------------------------------
; Selects PSG register 14, so that IN (PSG_STAT) gives the CAS-in byte, and
; reads the current CAS-in level.
; Output   : D = the level (bit 7: $00 or $80)
; Changes  : AF, D
cas_level:
                ld      a,CASIN_R14
                out     (PSG_REGS),a
                in      a,(PSG_STAT)
                and     $80
                ld      d,a
                ret

;--------------------------------
; Times one CAS-in half-period: counts until the next edge. The low and the
; high level each have their own loop, which tests bit 7 with ADD A,A; the
; cheaper the loop, the more counts per half and the finer the resolution,
; which matters at fast rates (at 3744 baud a leader half is only a few
; counts). The counts are relative: TAPION calibrates LOWLIM with this same
; loop.
; Input    : D = the current level (bit 7: $00 or $80); PSG register 14 selected
; Output   : D = the new level; B = the count to the edge; C set on a timeout
; Changes  : AF, B, D
cas_half:
                ld      b,1
                bit     7,d
                jr      nz,cas_half_hi
cas_half_lo:                            ; low: count until a rising edge
                in      a,(PSG_STAT)
                add     a,a             ; bit 7 -> C
                jr      c,cas_half_hiset
                inc     b
                jp      nz,cas_half_lo
                scf                     ; the count wrapped: timeout
                ret
cas_half_hi:                            ; high: count until a falling edge
                in      a,(PSG_STAT)
                add     a,a
                jr      nc,cas_half_loset
                inc     b
                jp      nz,cas_half_hi
                ret                     ; the ADD left C set: timeout
cas_half_hiset:
                ld      d,$80
                or      a
                ret
cas_half_loset:
                ld      d,$00           ; the ADD left C clear
                ret

;--------------------------------
; Classifies the last half-period (count in B) as long or short. LOWLIM is in
; quarter counts, so B*4 is compared: at fast rates the transition half at
; each leader/data boundary (about 1.5 x short) and a real long half (2 x)
; differ by too little for a whole-count threshold.
; Output   : C set if long (low tone), clear if short
; Changes  : AF
cas_islong:
                ld      a,b
                add     a,a
                add     a,a             ; B*4
                push    hl
                ld      hl,LOWLIM
                sub     (hl)            ; C if B*4 < LOWLIM: short
                pop     hl
                ccf
                ret

;--------------------------------
; Reads one data bit (its first edge already found).
; Output   : C = the bit
; Changes  : AF, B, D (silence reads as a 0, it never hangs)
cas_readbit:
                call    cas_half
                jp      c,cas_readbit_0 ; silence: a 0, as on the VG-8020
                call    cas_islong      ; long: a 0
                jp      c,cas_readbit_0
                call    cas_half        ; short: a 1, two high cycles, 4 halves
                call    cas_half
                call    cas_half
                scf
                ret                     ; (cas_readbit_0 is in inlin.asm, in front of $269A)

;--------------------------------
; $00E1 TAPION
; Function : Turns the motor on and locks onto a block's leader, measuring it
;            to set LOWLIM, the threshold TAPIN reads the bits with
; Output   : C set if it failed: CTRL+STOP pressed
; Registers: All
; Remark   : Silence and the motor's spin-up are waited out: openMSX plays
;            about 2 s of silence before a .cas leader and 1 s between blocks,
;            and a tape can have any gap. The previous block's last bytes can
;            also still be playing. So it (1) tests CTRL+STOP and waits
;            for an edge, again on each flat timeout (a silent tape is waited
;            on, as on the VG-8020); (2) skips CAS_SKIP edges; (3) measures CAS_RUNLEN
;            halves into LOWLIM; (4) checks CAS_VERIFY / 2 more full cycles
;            against it. A flat or a cycle that is not leader anywhere in (2)
;            to (4) starts over at (1). The loops are lean, so that their
;            overhead per half matches TAPIN's.
tapion:
                call    stmotr_on
                di
                call    cas_level
tapion_wait:
                call    cas_edge        ; through silence and spin-up
                ret     c               ; CTRL+STOP
                ld      b,CAS_SKIP & $FF ; 0 = 256
tapion_skip:
                push    bc
                call    cas_half
                pop     bc
                jr      c,tapion_wait   ; flat: not a sustained leader
                djnz    tapion_skip
                ld      hl,0            ; the sum of CAS_RUNLEN halves
                ld      c,CAS_RUNLEN
tapion_meas:
                call    cas_half
                jr      c,tapion_wait
                ld      a,l
                add     a,b
                ld      l,a
                jr      nc,tapion_nocy
                inc     h
tapion_nocy:
                dec     c
                jr      nz,tapion_meas
                ; LOWLIM = 1.75 x the average half, in quarter counts: the sum
                ; of 16 halves times 7 / 16. A long half is about 2 x short, the
                ; transition half at a boundary about 1.5 x, so 1.75 x rejects
                ; the latter with margin.
                ld      b,h             ; BC = the sum (D stays the level)
                ld      c,l
                add     hl,hl
                add     hl,hl
                add     hl,hl           ; 8 x
                or      a
                sbc     hl,bc           ; 7 x
                ld      b,4
        IF VDP = TMS99X8
                jr      tapion_avg
; $289F DECDIV, the math pack's: DAC := DAC / ARG, both doubles. A disk ROM calls it. Evidence: evidence/dbldiv_probe.py.
                ds      $289F - $
                call    dac_dbl
                jp      fp_div
        ENDIF
tapion_avg:
                srl     h
                rr      l
                djnz    tapion_avg      ; / 16
                ld      a,l
                ld      (LOWLIM),a
                ; Verify that it is a leader, not data still playing: data has
                ; no CAS_VERIFY short halves in a row (every byte has a long
                ; start bit). Whole cycles are compared, which are stable where
                ; single halves alternate: a leader cycle is 2 halves, so
                ; cycle * 2 < LOWLIM (below 1.75: a 0-bit cycle is 2.0) and
                ; cycle * 4 >= LOWLIM (0.875 or more: a 1-bit cycle measured
                ; against a lock on long halves is 0.5).
                ld      hl,LOWLIM
                call    cas_half        ; settle: the half the arithmetic ate
                call    cas_half        ; and the next
                ld      c,CAS_VERIFY / 2
tapion_verify:
                call    cas_half
                jr      c,tapion_wait
                ld      e,b             ; the cycle's first half
                call    cas_half
                jr      c,tapion_wait
                ld      a,b
                add     a,e             ; one cycle, in counts
                jr      c,tapion_wait   ; a dropout
                add     a,a             ; cycle * 2
                jr      c,tapion_wait
                cp      (hl)
                jr      nc,tapion_wait  ; 1.75 x or more: a 0 bit
                add     a,a             ; cycle * 4
                cp      (hl)
                jr      c,tapion_wait   ; below 0.875 x: the lock was on long halves
                dec     c
                jr      nz,tapion_verify
                ret                     ; C clear: locked

;--------------------------------
; $00E4 TAPIN
; Function : Reads one byte from the tape (after TAPION)
; Output   : A = the byte; C set for CTRL+STOP, the only way it fails
; Registers: All
; Remark   : It waits through silence and leaders of any length for a start
;            bit; a silence behind an edge counts as one long half, so as a
;            start bit, and bits that are not there are 0
;            (evidence/tapegap_probe.out). CTRL+STOP is tested before each
;            byte, on each timeout, and every 256 halves of the hunt for the
;            start bit, which can go through a whole leader. That last test
;            reads the STOP key alone, to cost less than one count.
tapin:
                call    cas_level
                call    cas_edge        ; the rest of the half it is in
                ret     c               ; CTRL+STOP
tapin_hunt:
                call    cas_half
                jr      c,tapin_quiet
                call    cas_islong      ; a long half: the start bit (a 0)
                jr      c,tapin_start
                dec     l               ; whatever it began with
                jr      nz,tapin_hunt
                in      a,(KBD_STAT)    ; row 7, by CAS_BREAK
                and     $10             ; Z: STOP is down
                call    z,cas_break
                ret     c
                jr      tapin_hunt
tapin_quiet:                            ; a silence is one long half, so a
                call    cas_edge        ; start bit, as on the VG-8020
                ret     c
tapin_start:
                call    cas_half        ; the start bit's second half
                ld      e,0
                ld      c,8
tapin_bit:
                call    cas_readbit
                rr      e               ; LSB first
                dec     c
                jr      nz,tapin_bit
                ld      a,e
                or      a               ; C clear
                ret

;--------------------------------
; C set if CTRL+STOP is down. Clear: keyboard row 7, with the STOP key, is
; selected (BREAKX leaves row 6 when STOP is down alone).
; Changes  : AF
cas_break:
                call    breakx
                ret     c
                in      a,(GIO_REGS)
                or      1               ; C clear
                out     (GIO_REGS),a
                ret

;--------------------------------
; Waits for the next edge, through any silence, testing CTRL+STOP before it and
; on each timeout.
; Input    : D = the current level; PSG register 14 selected
; Output   : D = the new level; C set if CTRL+STOP is down
; Changes  : AF, B, D
cas_edge:
                call    cas_break
                ret     c
                call    cas_half
                jr      c,cas_edge
                ret

;--------------------------------
; $00E7 TAPIOF
; Function : Ends reading from the tape: motor off, interrupts on
; Registers: none (A, F, BC, DE and HL kept, as on the VG-8020)
tapiof:
                push    af
                call    stmotr_off
                pop     af
                ei
                ret

;--------------------------------
; C = the half-period count of the high (cas_short) or low (cas_long) tone at
; the session's rate. A single load, so that the gap between cycles stays small
; enough for 2400 baud to read back.
; Changes  : AF, C
cas_short:
                ld      a,(CASBAUD)
                or      a
                ld      c,CAS_HHALF
                ret     z
                ld      c,CAS_HHALF24
                ret
cas_long:
                ld      a,(CASBAUD)
                or      a
                ld      c,CAS_LHALF
                ret     z
                ld      c,CAS_LHALF24
                ret

;--------------------------------
; Writes one cycle on CAS-out, which is low, and leaves it low.
; Input    : C = the half-period count, E = what has gone by of the low half
; Changes  : AF, B
cas_cycle:
                ld      a,c
                sub     e
                ld      b,a
cas_cycle_l:    djnz    cas_cycle_l
                ld      a,CASW_1
                out     (PPI_REGS),a
                ld      b,c
cas_cycle_h:    djnz    cas_cycle_h
                ld      a,CASW_0
                out     (PPI_REGS),a
                ret

;--------------------------------
; $00EA TAPOON
; Function : Turns the motor on and writes a block's leader
; Input    : A - 0 for a short leader, otherwise a long one
; Output   : C clear
; Registers: AF, BC, HL (DE kept, as on the VG-8020)
; Remark   : The motor first runs silent for 0.549 s and what the interrupts
;            take, as on the VG-8020: the timer and the keys go on
;            (evidence/tapewave_probe.out). The leader is HEADER x 256 cycles of the high tone (short) or HEADER
;            x 1024 (long): HEADER is 15 at 1200 baud, 31 at 2400.
tapoon:
                push    de
                push    af              ; long / short
                ; The rate, before the motor (its time is free): 2400 baud
                ; when the current speed holds CS240's values, else 1200.
                ld      hl,(LOW_)
                ld      de,(CS240)
                or      a
                sbc     hl,de           ; 0: 2400
                ld      a,h
                or      l
                sub     1               ; C if it was 0
                sbc     a,a             ; $FF: 2400, 0: 1200
                ld      (CASBAUD),a
                call    stmotr_on
                call    cas_quiet       ; with the interrupts as the caller has them
                di                      ; no jitter in the waveform
                ; One write to port C, as the VG-8020 leaves it: bits 6-7
                ; kept, motor on (bit 4 := 0), CAS-out low (bit 5 := 0), and
                ; keyboard row 7 in the low nibble. Interrupts are off, so the
                ; key scan cannot rewrite the row under it.
                in      a,(GIO_REGS)
                and     $C0
                or      7
                out     (GIO_REGS),a
                call    cas_short       ; C = the leader's half-period; Z: 1200
                ld      h,15            ; HEADER at 1200 baud
                jr      z,tapoon_hdr
                ld      h,31            ; HEADER at 2400 baud
tapoon_hdr:
                ld      l,0             ; HL = HEADER x 256: short
                pop     af
                or      a
                jr      z,tapoon_emit
                add     hl,hl
                add     hl,hl           ; HL = HEADER x 1024: long
tapoon_emit:
                ld      e,CAS_LEADT
                call    cas_cycle
                dec     hl
                ld      a,h
                or      l
                jr      nz,tapoon_emit
                or      a               ; C clear
                pop     de
                ret

;--------------------------------
; $00ED TAPOUT
; Function : Writes one byte to the tape (after TAPOON)
; Input    : A - the byte
; Output   : C set if CTRL+STOP is down: then the byte is not written
; Registers: AF, B, HL
; Remark   : A start bit (0), 8 data bits LSB first and 2 stop bits (1); a 0
;            is one cycle of the low tone, a 1 two cycles of the high tone.
;            CTRL+STOP is tested before each byte, as on the VG-8020; STOP
;            alone does not break. Returns with interrupts on or off as on
;            entry.
tapout:
                ld      l,a             ; the byte
                call    breakx          ; C: CTRL+STOP
                ret     c
                push    bc
                push    de
                ld      a,i             ; P/V: interrupts on; C clear (BREAKX)
                di
                push    af
                call    cas_long        ; the start bit: a 0
                ld      e,CAS_BYTET
                call    cas_cycle
                ld      d,8
tapout_bit:
                rrc     l               ; the next bit -> C; all 8: L as it was
                jr      c,tapout_one
                call    cas_long        ; a 0: one cycle of the low tone
                ld      e,CAS_BITT
                jr      tapout_next
tapout_one:
                call    cas_short       ; a 1: two cycles of the high tone
                ld      e,CAS_BITT
                call    cas_cycle
                ld      e,CAS_CYCT
tapout_next:
                call    cas_cycle
                dec     d
                jr      nz,tapout_bit
                call    cas_short       ; 2 stop bits: four high cycles
                ld      e,CAS_BITT
                call    cas_cycle
                ld      e,CAS_CYCT
                call    cas_cycle
                call    cas_cycle
                call    cas_cycle
                pop     af              ; C clear
                pop     de
                pop     bc
                ret     po
                ei
                ret

;--------------------------------
; $00F0 TAPOOF
; Function : Ends writing to the tape: 0.549 s of silence, as on the VG-8020,
;            then motor off, interrupts on
; Registers: none (A, F, BC, DE, HL kept, as on the VG-8020); CAS-out is left
;            as it was on entry
tapoof:
                push    af
                push    bc
                call    cas_quiet
                pop     bc
                pop     af
                jp      tapiof          ; motor off, interrupts on

; 0.549 s with the tone as it is: 65536 x 30 T (the MSX adds a wait state to
; every M1).
; Changes  : AF, BC
cas_quiet:
                ld      bc,0
cas_quiet_lp:
                dec     bc
                ld      a,b
                or      c
                jr      nz,cas_quiet_lp
                ret

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
