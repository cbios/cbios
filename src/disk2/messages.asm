; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; messages.asm -- 66h: the text of an error, which romtext.asm has.

f_explain:                      ; B = the error, DE = 64 bytes. Out: the text; B = 0, or B as it was when there is no text of its own
        ld (x_ptr),de
        xor a
        call romcall
        ld hl,BOUNCE + 16
        ld de,BOUNCE
        push bc
        ld b,0
        push bc
        ldir
        pop bc
        call give
        pop bc
        ld de,(r_de)
        xor a
        ret

; The drive that is being called shares its mechanism with another one: asks for its disk, and waits for a key that was not typed before.
k_prompt:
        ld hl,pr_txt
        ld de,BOUNCE + 16
        push de
        ld iy,(u_ptr)           ; not the letter that the driver gives: the user counts all drives
        ld a,(iy+D_NUM)
        add a,'A' - 1
        ld bc,PR_LEN
        ldir
        ld (BOUNCE + 16 + PR_LET),a
        pop hl
        ld b,PR_LEN - 2
        call pr_out
        push hl
        ld hl,(PUTPNT)
        ld (GETPNT),hl
kp_1:   ld ix,CHGET
        call bios
        cp 3                    ; Ctrl-C is not a key here
        jr z,kp_1
        pop hl
        ld b,2                  ; to the next line after the key
pr_out: ld ix,CHPUT
        jp charout
pr_txt: db 13,10,"Insert disk for drive "
PR_LET  equ $ - pr_txt
        db "A:",13,10,"and strike a key when ready ",13,10
PR_LEN  equ $ - pr_txt

; Service A of bank 0 of our ROM (rom.asm, service), with B, C and DE; HL becomes BOUNCE + 16. Out: A, F, B and C from it. What passes through BOUNCE lies from
; BOUNCE + 16 on. Changes the other registers.
romcall:
        push af
        pop hl
        ld (BOUNCE),hl
        ld (BOUNCE + 2),bc
        ld (BOUNCE + 4),de
        ld hl,BOUNCE + 16
        ld (BOUNCE + 6),hl
        ld a,(MASTER)
        ld (BOUNCE + 8),a
        call page1
        ld (BOUNCE + 9),a
        ld hl,4010h
        ld (BOUNCE + 10),hl
        call dio_z
        ld bc,(BOUNCE + 2)
        ld iy,(u_ptr)
        ret
