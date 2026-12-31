; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; dates.asm -- the functions for the date and the time; the clock chip keeps both.

; DE = the time, HL = the date, A = 0, as the clock has them now (clock.asm).
readclock:
        push ix
        push iy
        ld a,3
        call romcall
        pop iy
        pop ix
        ld de,(BOUNCE + 16)
        ld hl,(BOUNCE + 18)
        xor a
        ret

f_gdate:                        ; 2Ah: HL = the year, D = the month, E = the day, A = the day of the week, 0 = Sunday
        call readclock
        ld a,h
        srl a                   ; years from 1980
        push af
        ld a,l
        and 1Fh
        ld e,a
        add hl,hl
        add hl,hl
        add hl,hl
        ld a,h
        and 0Fh
        ld d,a
        pop af
        push af
        push de
        call weekday
        pop de
        pop bc
        push af
        ld l,b
        ld h,0
        ld bc,1980
        add hl,bc
        pop af
        ret

; A = the day of the week of day E of month D, A years from 1980.
weekday:
        ld c,a                  ; a day more per year, and one more for every leap year that has had its 29 February
        ld a,d
        cp 3
        ld a,c
        jr nc,wk1
        dec a                   ; before 1980's own it is -1, which makes -1 / 4 + 1 = 0 below
wk1:    sra a
        sra a
        inc a
        add a,c                 ; at most 125
        ld hl,wdmonth - 1
        ld b,0
        ld c,d
        add hl,bc
        add a,(hl)
        add a,e
        inc a                   ; 1 January 1980 was a Tuesday, 2; days begin at 1
wk2:    sub 7
        jr nc,wk2
        add a,7
        ret

bad:    ld a,0FFh
        ret

f_sdate:                        ; 2Bh: HL = the year, D = the month, E = the day. Out: A = 0 or FFh
        ld bc,-1980
        add hl,bc
        jr nc,bad
        ld a,h
        or a
        jr nz,bad
        ld a,l
        cp 100
        jr nc,bad
        ld b,a                  ; the year in the chip
        ld a,d
        dec a
        cp 12
        jr nc,bad
        ld c,a
        push bc
        ld b,0
        ld hl,mdays
        add hl,bc
        pop bc
        ld c,(hl)
        cp 1
        jr nz,sd_1
        ld a,b
        and 3
        jr nz,sd_1
        inc c
sd_1:   ld a,e
        dec a
        cp c
        jr nc,bad
        push bc
        push de
        call clockstop
        pop de
        ld a,e
        ld c,7
        call setdig
        ld a,d
        call setdig
        pop bc
        ld a,b
        push bc
        ld c,11
        call setdig
        pop bc
        ld a,1                  ; the leap year counter is in the chip's second block
        call clockmode
        ld a,b
        and 3
        ld b,a
        ld a,11
        out (RTC_REG),a
        ld a,b
        out (RTC_DATA),a
        jr clockgo

f_gtime:                        ; 2Ch: H = the hours, L = the minutes, D = the seconds, E = 0
        call readclock
        ex de,hl
        add hl,hl               ; hours, minutes and half seconds: 5, 6 and 5 bits
        add hl,hl
        add hl,hl
        ld a,(BOUNCE + 17)
        rrca
        rrca
        rrca
        and 1Fh
        ld l,h
        ld h,a
        ld a,l
        and 3Fh
        ld l,a
        ld a,(BOUNCE + 20)
        ld d,a
        ld e,0
        ld a,l
        ret

f_stime:                        ; 2Dh: H = the hours, L = the minutes, D = the seconds. Out: A = 0 or FFh
        ld a,h
        cp 24
        jr nc,bad
        ld a,l
        cp 60
        jp nc,bad
        ld a,d
        cp 60
        jp nc,bad
        push hl
        push de
        call clockstop
        pop de
        ld a,d
        ld c,0
        call setdig
        pop hl
        ld a,l
        call setdig
        ld a,h
        call setdig
clockgo:
        ld a,8                  ; it runs again, block 0
        call clockmode
        xor a
        ret

; The clock stands still, and its registers are those of the date and the time.
clockstop:
        xor a
clockmode:                      ; A = the block; bit 3: it runs. The alarm's bit stays. Keeps BC, DE and HL.
        push bc
        ld b,a
        ld a,13
        out (RTC_REG),a
        in a,(RTC_DATA)
        and 4
        or b
        out (RTC_DATA),a
        pop bc
        ret

; Writes A as two digits to registers C and C + 1. C goes on by 2. Changes AF and B. The tens are 0 meanwhile: the old ones could make an
; hour like 25, which openMSX's chip changes at once.
setdig: push af
        inc c
        xor a
        call st_put
        dec c
        dec c
        pop af
        ld b,-1
st_1:   inc b
        sub 10
        jr nc,st_1
        add a,10
        call st_put
        ld a,b
st_put: push af
        ld a,c
        out (RTC_REG),a
        pop af
        out (RTC_DATA),a
        inc c
        ret
