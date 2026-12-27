; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; lineedit.asm -- a line from the keyboard, with its editing keys and the lines typed before (Command Specification, chapter 2).
; The line is in linebuf, which starts at a page: a position is the low byte of an address.

; Out: linebuf, le_len. le_max: the most characters, up to 255. Return is echoed as CR alone.
editline:
        push ix
        xor a
        ld (le_len),a
        ld (le_pos),a
        ld (le_ins),a
        ld (le_hist),a          ; not a line from the list
        ld a,(CSRX)
        dec a
        ld (le_col),a
        call el_shape
el_key: call key
        ld e,a
        ld hl,el_tab            ; the editing keys
        cp 7Fh
        jr z,el_1
        cp 20h
        jp nc,el_char
el_1:   ld a,(hl)
        inc hl
        or a
        jp z,el_char
        cp e
        jr z,el_2
        inc hl
        inc hl
        jr el_1
el_2:   ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        ld bc,el_key
        push bc
        jp (hl)
el_tab: db 7Fh
        dw el_del
        db 13
        dw el_enter
        db 8
        dw el_bs
        db 1Dh
        dw el_left
        db 1Ch
        dw el_right
        db 1Eh
        dw el_up
        db 1Fh
        dw el_down
        db 12h
        dw el_ins
        db 0Bh
        dw el_home
        db 1Bh
        dw el_clear
        db 15h
        dw el_clear
        db 18h
        dw el_clear
        db 0Ah
        dw el_none
        db 3
        dw el_ctl
        db 10h
        dw el_ctl
        db 0Eh
        dw el_ctl
        db 13h
        dw el_ctl
        db 0

el_ctl: ld a,e                  ; Ctrl-C ends the program; the printer; a pause
        jp control
el_none:
        ret

el_ins: ld a,(le_ins)
        cpl
        ld (le_ins),a
; The cursor: a line while inserting, else a block.
el_shape:
        ld a,1Bh
        call putc
        ld a,(le_ins)
        and 1
        add a,'x'
        call putc
        ld a,'4'
        jp putc
; "ESC K": the screen behind the cursor is wiped to the end of its line.
el_wipe:
        ld a,1Bh
        call putc
        ld a,'K'
        jp putc

el_left:
        ld a,(le_pos)
        or a
        ret z
        dec a
        jr el_back
el_home:
        xor a
el_back:                        ; back to position A
        ld c,a
        ld a,(le_pos)
        call width
        ld a,c
        ld (le_pos),a
        jr el_backto
el_right:                       ; over a character: it is shown again
        ld hl,le_pos
        ld a,(le_len)
        cp (hl)
        ret z
        ld l,(hl)
        ld h,linebuf / 256
        ld a,(hl)
        call showat
        ld hl,le_pos
        inc (hl)
        ret
; The cursor is HL columns behind the line's start: back to the one of position (le_pos).
el_backto:
        ld a,(le_pos)
        call width1
        or a
        sbc hl,de
        ld a,8
; A, HL times.
times:  ld b,a
tms_1:   ld a,h
        or l
        ret z
        ld a,b
        call putc
        dec hl
        jr tms_1

el_bs:  ld a,(le_pos)
        or a
        ret z
        dec a
        call el_old
        call el_back
        jr eb_0
el_del: ld a,(le_pos)           ; the character under the cursor goes
        ld hl,le_len
        cp (hl)
        ret z
        call el_old
eb_0:   ld a,(le_pos)
        ld e,a
        ld hl,le_len
        ld a,(hl)
        dec (hl)
        sub e
        ld c,a
        ld b,0
        dec c
        jr z,eb_1
        ld d,linebuf / 256
        ld h,d
        ld l,e
        inc l
        ldir
eb_1:   jr el_show

; A character that is typed: over the one at the cursor, or before it.
el_char:
        ld c,e
        ld hl,el_key
        push hl
        call el_old
        ld a,(le_pos)
        ld l,a
        ld h,linebuf / 256
        ld a,(le_len)
        cp l
        jr z,ec_add
        ld a,(le_ins)
        or a
        jr nz,ec_ins
        ld (hl),c
        ld a,(le_len)
        call width1
        ld hl,(le_wide)
        or a
        sbc hl,de
        jp z,el_right           ; as wide as the one before: the rest stays
        jr ec_step
ec_add: call ec_room
        ld (hl),c
        ld hl,le_len
        inc (hl)
        jp el_right
ec_ins: call ec_room
        push bc
        ld a,(le_len)
        sub l
        ld c,a
        ld b,0
        ld a,(le_len)
        ld l,a                  ; HL = the end; the rest one place up
        ld d,h
        ld e,a
        inc e
        inc c
        lddr
        pop bc
        ld a,(le_pos)
        ld l,a
        ld h,linebuf / 256
        ld (hl),c
        ld hl,le_len
        inc (hl)
ec_step:
        call el_right
        jr el_show
ec_room:                        ; is there room for one more? If not, the bell, and it is dropped
        ld a,(le_max)
        ld b,a
        ld a,(le_len)
        cp b
        ret c
        pop hl
        ld a,7
        jp putc

; Before a change: remembers how wide the line is. Keeps the registers.
el_old: push af
        push hl
        push bc
        push de
        ld a,(le_len)
        call width
        ld (le_wide),hl
        pop de
        pop bc
        pop hl
        pop af
        ret
; After a change: the line from the cursor on, blanks over what is left of the old one, and the cursor back.
el_show:
        call el_rest
        ld hl,(le_wide)
        or a
        sbc hl,de
        jr nc,esh_1
        ld hl,0
esh_1:   push hl
        add hl,de
        ex (sp),hl
        ld a,' '
        call times
        call el_wipe
        pop hl
        jp el_backto
; The line from the cursor on. Out: DE = the width of the line.
el_rest:
        ld a,(le_pos)
erst_1:   ld hl,le_len
        cp (hl)
        jr nc,width1
        ld l,a
        ld h,linebuf / 256
        push hl
        ld a,(hl)
        call showat
        pop hl
        ld a,l
        inc a
        jr erst_1

; Shows character A; in the line, HL = its place there: a tab as blanks, a control character as ^ and a letter.
showat: cp 9
        jr nz,sc_1
        ld a,l
        call width
        ld b,l
es_t:   ld a,' '
        call putc
        inc b
        call tabstop
        jr nz,es_t
        ret
sc_1:   cp 20h
        jr nc,sc_2
        add a,40h
        push af
        ld a,'^'
        call putc
        pop af
sc_2:   cp 7Fh
        jp nz,putc
        ld a,' '
        jp putc
; Z: B columns from the line's start is a tab stop. Changes AF.
tabstop:
        push hl
        ld hl,le_col
        ld a,b
        add a,(hl)
        pop hl
        and 7
        ret
; DE = the width of the line's first A characters. Keeps HL, BC.
width1: push hl
        call width
        ex de,hl
        pop hl
        ret
; HL = the same. Keeps BC, DE.
width:  push bc
        push de
        ld c,a
        ld hl,0
        or a
        jr z,wi_x
        ld de,linebuf
wi_1:   ld a,(de)
        inc hl
        cp 20h
        jr nc,wi_n
        inc hl
        cp 9
        jr nz,wi_n
        dec hl
        ld b,l
wi_t:   call tabstop
        jr z,wi_n
        inc b
        inc hl
        jr wi_t
wi_n:   inc e
        dec c
        jr nz,wi_1
wi_x:   pop de
        pop bc
        ret

el_clear:                       ; the line is empty, and inserting is over
        call el_empty
el_block:
        xor a
        ld (le_ins),a
        jp el_shape
el_empty:
        call el_old
        call el_home
        xor a
        ld (le_len),a
        ld (le_hist),a
        jp el_show

; Return: the end. The line joins the list, unless it is empty or came from there and was not changed.
el_enter:
        pop hl                  ; not back to el_key
        call el_rest
        call el_wipe
        call el_block
        ld a,13
        call putc
        xor a
        ld (outcol),a
        ld a,(le_len)
        ld l,a
        ld h,linebuf / 256
        ld (hl),0
        or a
        jr z,en_x
        ld hl,linebuf           ; the printer gets the line now
        ld a,(prnecho)
        or a
        jr z,en_1x
en_p:   ld e,(hl)
        inc hl
        ld a,e
        or a
        ld e,13
        jr z,en_p1
        ld e,a
        call print
        jr en_p
en_p1:  call print
en_1x:   call histsame
        call nz,histadd
en_x:   pop ix
        ret

; --- the list: up to 256 bytes, every line with a 0 behind it, the oldest first. (h_len) bytes are in use, (h_pos) = the
; place between two lines from where "up" gives the one before and "down" the one after it ---
el_up:  ld hl,(h_len)
        ld a,h
        or l
        ret z
        ld a,(le_hist)
        or a
        ld de,(h_cur)           ; from a line of the list: the one before that
        jr nz,eu_1
        ld de,(h_pos)
eu_1:   ld a,d
        or e
        jr nz,eu_2
        ex de,hl                ; before the first one comes the last one
eu_2:   ld hl,histbuf
        add hl,de
        dec hl                  ; the 0 of the line wanted
eu_3:   dec de                  ; to its start
        ld a,d
        or e
        jr z,eu_4
        dec hl
        ld a,(hl)
        or a
        jr nz,eu_3
eu_4:   jr el_take
el_down:
        ld hl,(h_len)
        ld a,h
        or l
        ret z
        ld a,(le_hist)
        or a
        ld de,(h_pos)
        jr z,ed_1
        ld de,(h_nxt)
ed_1:   ld hl,(h_len)
        or a
        sbc hl,de
        jr nz,el_take
        ld de,0
; The line at DE of the list takes the place of what was typed.
el_take:
        push de
        call el_empty
        pop de
        ld (h_cur),de
        ld hl,histbuf
        add hl,de
        ld de,linebuf
        ld a,(le_max)
        ld b,a
        inc b
tk_1:   ld a,(hl)
        inc hl
        or a
        jr z,tk_2
        dec b
        jr z,tk_1a
        ld (de),a
        inc e
        jr tk_1
tk_1a:  inc b                   ; too long for this buffer
        jr tk_1
tk_2:   ld a,e
        ld (le_len),a
        ld de,histbuf
        or a
        sbc hl,de
        ld (h_nxt),hl
        ld a,1
        ld (le_hist),a
        call el_rest
        ld a,(le_len)
        ld (le_pos),a
        jp el_block

; Z: the line is the one taken from the list last, and h_pos goes behind that one.
histsame:
        ld a,(le_hist)
        dec a
        ret nz
        ld hl,(h_cur)
        ld de,histbuf
        add hl,de
        ld de,linebuf
hs_1:   ld a,(de)
        cp (hl)
        ret nz
        inc hl
        inc de
        or a
        jr nz,hs_1
        ld hl,(h_nxt)
        ld (h_pos),hl
        ret
; The line at the end of the list; the oldest ones make room.
histadd:
        ld a,(le_len)
        ld c,a
        ld b,0
        inc bc
ha_1:   ld hl,(h_len)
        add hl,bc
        ld de,257
        or a
        sbc hl,de
        jr c,ha_4
        push bc
        ld hl,histbuf           ; the first line goes
        ld bc,(h_len)
        xor a
        cpir
        ld (h_len),bc
        ld a,b
        or c
        jr z,ha_3
        ld de,histbuf
        ldir
ha_3:   pop bc
        jr ha_1
ha_4:   ld hl,(h_len)
        ld de,histbuf
        add hl,de
        ex de,hl
        ld hl,linebuf
        push bc
        ldir
        pop bc
        ld hl,(h_len)
        add hl,bc
        ld (h_len),hl
        ld (h_pos),hl
        ret

; A line for a read from CON: with CR and LF, both also on the screen; linepos and lineleft are set.
getline:
        ld a,LINEMAX
        ld (le_max),a
        call editline
        ld a,10
        call putc
        ld a,(le_len)
        ld l,a
        ld h,linebuf / 256
        ld (hl),13
        inc hl
        ld (hl),10
        ld h,0
        ld l,a
        inc hl
        inc hl
        ld (lineleft),hl
        ld hl,linebuf
        ld (linepos),hl
        ret
