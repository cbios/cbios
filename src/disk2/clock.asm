; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; clock.asm -- in bank 0: the clock chip (RP5C01; MSX2 Technical Handbook): 13 registers of one decimal digit each.

; At HL: the time (hours, minutes, seconds / 2: 5, 6 and 5 bits), the date (years from 1980, month, day: 7, 4 and 5 bits), the seconds; the 13
; digits lie from HL + 8 on.
clock:  push hl
        ld a,13                 ; the mode register: block 0 is the time
        out (RTC_REG),a
        in a,(RTC_DATA)
        and 0Ch
        out (RTC_DATA),a
        ld de,8
        add hl,de
ck_1:   push hl
        xor a
        out (RTC_REG),a
        in a,(RTC_DATA)
        ld b,a
        ld c,0
ck_lp:  ld a,c
        out (RTC_REG),a
        in a,(RTC_DATA)
        and 0Fh
        ld (hl),a
        inc hl
        inc c
        ld a,c
        cp 13
        jr nz,ck_lp
        xor a                   ; a second went by: read again
        out (RTC_REG),a
        in a,(RTC_DATA)
        cp b
        jr z,ck_2
        pop hl
        jr ck_1
ck_2:   pop af
        dec hl
        call digits             ; the years
        ld d,a
        call digits             ; the month
        ld c,a                  ; the date: years * 512 + month * 32 + day
        ld a,d
        add a,a
        ld d,a
        ld a,c
        rrca
        rrca
        rrca
        ld c,a
        and 1
        or d
        ld d,a
        ld a,c
        and 0E0h
        ld e,a
        call digits             ; the day
        or e
        ld e,a
        push de
        dec hl                  ; the day of the week
        call digits             ; the hours
        ld d,a
        call digits             ; the minutes
        push hl
        call shift5
        pop hl
        call digits             ; the seconds
        ld b,a
        rra
        and 1Fh
        or e
        ld e,a
        pop hl                  ; the date
        ex (sp),hl
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        pop de
        ld (hl),e
        inc hl
        ld (hl),d
        inc hl
        ld (hl),b
        ret

; DE = the hours D and the minutes A in their places: D * 2048 + A * 32
shift5: ld l,a
        ld h,0
        ld a,d
        add a,a
        add a,a
        add a,a
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        or h
        ld d,a
        ld e,l
        ret

; A = the two digits that end at HL, the tens there and the ones before it. HL goes on by 2; changes C.
digits: ld a,(hl)
        add a,a
        ld c,a
        add a,a
        add a,a
        add a,c
        dec hl
        add a,(hl)
        dec hl
        ret
