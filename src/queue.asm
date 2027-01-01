; queue.asm -- the music queues: LFTQ, PUTQ, GETVCP and GETVC2, and the address of a queue's block at its fixed place.
; main.asm includes it where they fill the space in front of it: before BEEP on an MSX1, before BREAKX from the MSX2 on.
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
; $1504
; Not a documented entry, but a cartridge calls it on every generation.
; Function : The address of a music queue's block, in the table at QUEUES
; Input    : A  - the queue's number
; Output   : HL - the block; A, C - its distance from the start of the table; B - 0
; Registers: F
; Remark   : From the MSX2 on, $1504 is two instructions further in the same routine, as in the makers' ROMs: the distance is 2 * A + B.
        IF VDP = TMS99X8
                ds      $1504 - $
        ELSE
                include "basic/island-1502.asm" ; BASIC's code in this padding
        ENDIF
calc_queue_address:
                rlca
                ld      b,a             ; 2 * A
                rlca
                add     a,b             ; 6 * A
                ld      c,a
                ld      b,0
                ld      hl,(QUEUES)     ; See QUETAB in systemvars.asm.
                add     hl,bc
                ret

