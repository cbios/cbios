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
S1990_CPU:      equ     6               ; the register that picks the CPU
CPU_Z80:        equ     $60
CPU_R800:       equ     $40             ; R800, ROM mode
CPU_DRAM:       equ     $00             ; R800, DRAM mode
PAUSE_LED:      equ     $A7             ; bit 7: the turbo LED
CHGCPU_LED:     equ     CASPRV          ; the last byte written to it;
                                        ; bit 1: the Z80 runs
CHGCPU_SP:      equ     $FFFD           ; the stack pointer while CPUs change

CPU_NO_EI:      equ     $00FF           ; I = 0 with flags that `ld a,i` never gives

BOOT_SP:        equ     $F0A0           ; the start-up's stack
BOOT_FRAME:     equ     BOOT_SP - 24    ; chgcpu_out's 11 words and a return

;--------------------------------
; The start of the start-up, on either CPU and without RAM: at power-on nothing
; is mapped yet. It ends on the Z80, with the R800 standing at chgcpu_out.
; At power-on the R800 starts at $0000 and comes through cpu_start_r800 by
; itself. After a jump to $0000 it stands there already and gets
; there through the frame; RAM is in page 3 then.
cpu_start:
                ld      hl,CPU_NO_EI    ; I = 0, interrupts stay off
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
                call    check_expanded  ; EXPTBL is read below
                ld      a,$02           ; the Z80 runs, the turbo LED is off
                ld      (CHGCPU_LED),a
                out     (PAUSE_LED),a
                in      a,(SYSFLAGS)    ; bit 7 is kept: 0 at power-on, 1 once the logo has been shown
                and     $80
                or      $20             ; bit 5 stays 1 from here on
                out     (SYSFLAGS),a
                ld      a,$80           ; the PCM: silence, with the sound switched on
                out     (PCM_DATA),a
                ld      a,PCM_PLAYS
                out     (PCM_CTRL),a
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
                push    hl              ; a program that switches by itself lays the same
                push    de              ; frame: this order, and the stack pointer in
                push    bc              ; CHGCPU_SP
                push    af
                ld      c,a
                and     $7F
                cp      3
                jr      nc,chgcpu_end
                di
                push    ix
                push    iy
                ex      af,af'
                exx
                push    hl
                push    de
                push    bc
                push    af
                exx
                ld      a,i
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
                pop     hl
                ld      a,h
                ld      i,a
                inc     l
                jr      z,chgcpu_pop    ; CPU_NO_EI: the start-up
                ei
chgcpu_pop:
                pop     af
                ex      af,af'
                pop     bc
                pop     de
                pop     hl
                exx
                pop     iy
                pop     ix
chgcpu_end:
                pop     af
                pop     bc
                pop     de
                pop     hl
                ret

;--------------------------------
; The interrupt routine's read of the VDP's status register.
; Output   : A  - status register 0, acknowledged
; Registers: AF
; A cartridge adapted to the turbo R copies the first three bytes over the
; call in the interrupt routine, in the BIOS copy in RAM: they have to work
; there too. A handler at H.KEYI that adds 2 to its return address, to skip
; an IN A,($99), comes back in the call's last byte: at $29xx that is
; ADD HL,HL, which does no harm.
vdp_status:
                in      a,(VDP_STAT)
                or      a
                ret

;--------------------------------
; $0183 GETCPU
; Function : Tells which CPU runs
; Input    : None
; Output   : A  - 0: Z80, 1: R800 in ROM mode, 2: R800 in DRAM mode
; Registers: AF
; Remark   : F is $81 on the Z80, $01 in ROM mode and $00 in DRAM mode; on the
;            R800 its bits 5 and 3 are those of F at entry.
getcpu:
                push    bc
                push    af
                pop     bc              ; C = F at entry
                ld      a,S1990_CPU
                out     (S1990_REG),a
                in      a,(S1990_DATA)
                and     $60
                rlca
                rlca                    ; $81, $01 or $00
                ld      b,a
                add     a,a
                jr      nc,getcpu_r800
                ld      c,b
                ld      b,0
                jr      getcpu_end
getcpu_r800:
                ld      a,c
                and     $28
                or      b
                ld      c,a
                ld      a,2
                sub     b
                ld      b,a
getcpu_end:
                push    bc
                pop     af
                pop     bc
                ret

; The PCM calls. Their work is in the sub-ROM, in pcm.asm, which also says what
; goes in and comes out. It runs on the R800: the Z80 hands it over and takes
; over again after.
; $0189 PCMREC
pcmrec:
                ld      ix,SUB_PCMREC
                jr      pcm_call
; $0186 PCMPLY
pcmply:
                ld      ix,SUB_PCMPLY
pcm_call:
                push    af
                call    getcpu
                or      a
                jr      nz,pcm_on_r800
                inc     a
                call    chgcpu
                pop     af
                call    extrom
                push    af
                xor     a
                call    chgcpu          ; and interrupts on
                pop     af
                ret
pcm_on_r800:
                pop     af
                call    extrom
                ei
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

;--------------------------------
; PRINT USING printed A, a character of the format that is no field; HL = the next one, B = how many are left. In the kanji
; mode the first half of a kanji takes the character behind it along, whatever that is, as on the FS-A1GT.
; Evidence: probes/basic/answers/kanjiusing.tr.out.
pu_half:
                xor     $20             ; $81-$9F and $E0-$FC in one stretch
                sub     $A1
                cp      $3C
                jr      nc,pu_half_none
                ld      a,b
                or      a
                jr      z,pu_half_none
                push    hl              ; the kanji mode: the second of the 8 bytes in SLTWRK of the sub-ROM's slot
                ld      a,(EXBRSA)
                ld      l,a
                and     3
                add     a,a
                add     a,a
                ld      h,a
                ld      a,l
                rrca
                rrca
                and     3
                or      h
                add     a,a
                add     a,a
                add     a,a
                add     a,(SLTWRK + 1) & $FF
                ld      l,a
                ld      h,SLTWRK / 256
                ld      a,(hl)
                pop     hl
                or      a
                jr      z,pu_half_none
                ld      a,(hl)
                rst     $18
                inc     hl
                dec     b
pu_half_none:
                jp      pu_scan

; vim:ts=8:expandtab:filetype=z8a:syntax=z8a:
