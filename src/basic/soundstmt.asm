; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; soundstmt.asm -- SOUND register, value: one byte to a register of the sound chip, at once.
; CLEAN-ROOM: from the public MSX-BASIC language reference and what the VG-8020 answers (docs/keywords/SOUND.md).
;
; Registers 0 to 13; another is Illegal function call, as is a value outside 0 to 255 (outside an integer it is Overflow).
; The two high bits of register 7 set the direction of the joystick ports and stay as they are: SOUND 7,255 leaves $BF there.
ex_sound:
                call    eval_byte_arg
                cp      14                  ; registers 0..13 are the writable PSG set;
                jp      nc,err_illegal      ; 14..255 -> Illegal function call (ERR5)
                ; The register rides the stack, not C: evaluating a variable clobbers C,
                ; so `V=12:SOUND 8,V` would write the wrong register (the VG-8020 reads 12).
                push    af
                rst     $08
                db      ','
                call    eval_byte_arg
                ld      e,a                 ; the value
                pop     af                  ; the register
                cp      7
                jr      nz,snd_put
                call    $0096               ; RDPSG: the mixer keeps its two bits for the joystick port
                xor     e
                and     $C0
                xor     e
                ld      e,a
                ld      a,7
snd_put:
                jp      $0093               ; WRTPSG
