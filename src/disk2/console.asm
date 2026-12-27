; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; console.asm -- the character functions 01h to 0Bh, and 70h. They use the keyboard and the screen, or what the standard handles
; 0 and 1 were given instead (Function Specification 3.2 to 3.12, 3.92).

; --- where the characters go ---

; B = the state of the redirection: bit 0 the input, bit 1 the output. Changes AF, HL, IX.
redir:  ld a,(rd_over)
        ld b,a
        ld a,(rd_set)           ; 70h has set it, until a function that changes handles
        or a
        ret nz
        ld b,a
        call rd_one
        jr z,rd_1x
        set 0,b
rd_1x:   push bc
        ld b,1
        call rd_one
        pop bc
        ret z
        set 1,b
        ret
rd_one: push bc                 ; Z: handle B is the console
        call gethnd
        pop bc
        ret c                   ; closed: NZ, and the error comes at its use
        ld a,(ix+R_DEV)
        or a
        ret

f_redir:                        ; 70h: A = 1: B is the new state. Out: B = the state before
        ld c,a
        ld d,b
        call redir
        ld a,c
        dec a
        jr nz,rf_1
        ld a,d
        ld (rd_over),a
        ld a,1
        ld (rd_set),a
rf_1:   xor a
        ret

; --- the keyboard ---

; CTRL + STOP ends the program. Changes AF.
stopchk:
        ld a,(INTFLG)
        cp 3
        ret nz
        xor a
        ld (INTFLG),a
        ld hl,(PUTPNT)          ; its key code goes with it
        ld (GETPNT),hl
        ld a,E_STOP
        jr brk
ctrlc:  ld a,E_CTRLC
brk:    ld c,a
        xor a
        ld (chsaved),a
        ld (prnecho),a
        ld b,a
        ld a,c
        jp r_abort

; A = a key, the saved one first; waits for one. Keeps BC, DE, HL, IX.
key:    call stopchk
        ld a,(chsaved)
        or a
        jr z,ky_1
        push af
        xor a
        ld (chsaved),a
        pop af
        ret
ky_1:   push ix
        ld ix,CHGET
        call bios
        pop ix
        push af
        call stopchk
        pop af
        ret

; Z: no key is waiting. After a "no" it stays "no" until the next timer interrupt, which brings the keys; as on 2.20. Changes AF.
iskey:  push hl
        push de
        ld hl,(JIFFY)
        ld de,(nokeyat)
        or a
        sbc hl,de
        jr z,ik_1
        ld hl,(GETPNT)
        ld de,(PUTPNT)
        or a
        sbc hl,de
        jr nz,ik_1
        ld hl,(JIFFY)
        ld (nokeyat),hl
        cp a
ik_1:   pop de
        pop hl
        ret

; The keys that every character function looks for. Out: NZ and A = the character that waits, Z: none. Keeps BC, DE, HL.
ctlkeys:
        call stopchk
        ld a,(chsaved)
        or a
        ret nz
        call iskey
        ret z
        call key
        call control
        ret z
        ld (chsaved),a
        or a
        ret
; What the key A does. Z: it was one of those, and is gone.
control:
        cp 3
        jr z,ctrlc
        cp 13h
        jr z,ct_s
        cp 10h
        jr z,ct_p
        cp 0Eh
        ret nz
        xor a
        ld (prnecho),a
        ret
ct_p:   ld a,1
        ld (prnecho),a
        cp a
        ret
ct_s:   call key
        cp 3
        jp z,ctrlc
        cp a
        ret

; A = a character from the standard input, which may be a file. Keeps DE, HL.
input:  push hl
        push de
        call redir
        pop de
        pop hl
        rr b
        jp nc,key
        ld b,0
; A = a character from handle B.
inchar: push hl
        push de
        ld de,onechar
        ld hl,1
        call f_read
        pop de
        pop hl
        or a
        ld b,a
        ld a,E_INERR
        jp nz,r_abort
        ld a,(onechar)
        ret

; --- the screen ---

; E = a character for the standard output, as it is. Keeps DE, HL.
output: push hl
        push de
        call redir
        pop de
        ld a,e
        bit 1,b
        jr nz,ou_file
        call putc
        pop hl
        ret
ou_file:
        ld h,1
        jr ou_1
; E = a character for handle H. Keeps DE, HL.
outchar:
        push hl
ou_1:   push de
        ld a,e
        ld (onechar),a
        ld de,onechar
        ld b,h
        ld hl,1
        call f_write
        pop de
        ld b,a
        or a
        jr nz,ou_err
        ld a,h
        or l
        pop hl
        ret nz
        ld b,E_DKFUL
ou_err: ld a,E_OUTERR
        jp r_abort

; E = a character, with tabs as spaces, by the column that was counted, and the printer's echo. Keeps DE, HL.
conout: call ctlkeys
conout1:
        push hl
        ld a,e
        cp 9
        jr nz,co_1
        ld e,' '
co_tab: call co_1c
        ld a,(outcol)
        and 7
        jr nz,co_tab
        ld e,9
        jr co_2
co_1:   call co_1c
co_2:   pop hl
        ret
co_1c:  call output             ; one character, counted
        call count
        ld a,(prnecho)
        or a
        ret z
print:  push hl                 ; E to the printer
        ld h,4
        call outchar
        pop hl
        ret
; outcol is the column behind character E. Changes A, HL.
count:  ld hl,outcol
        ld a,e
        cp 13
        jr nz,cc1_1
        ld (hl),0
cc1_1:  cp 8
        jr nz,cc1_2
        ld a,(hl)
        or a
        ret z
        dec (hl)
        ret
cc1_2:  cp 20h
        ret c
        inc (hl)
        ret

; --- the functions ---

ret_al: ld l,a                  ; the old functions give A in L too
        ld h,0
        ret

f_conin:                        ; 01h
        call getchar
        ld e,a
        push de
        cp 20h                  ; of the control characters only BS, TAB, LF and CR are shown
        jr nc,cn_1
        cp 13
        jr z,cn_1
        sub 8
        cp 3
        jr nc,cn_2
cn_1:   call conout1
cn_2:   pop de
        ld a,e
        jr ret_al
f_innoe:                        ; 08h
        call getchar
        jr ret_al
getchar:                        ; a character that is not a control key
        call input
        call control
        jr z,getchar
        ret

f_conout:                       ; 02h
        jr conout

f_auxin:                        ; 03h
        ld b,3
        call inchar
        jr ret_al
f_auxout:                       ; 04h
        ld h,3
        jp outchar
f_lstout:                       ; 05h
        jr print

f_dirio:                        ; 06h: E = FFh: a key, or 0
        ld a,e
        inc a
        jr z,di_1
        call output
        xor a
        jr ret_al
di_1:   call stopchk
        call redir
        rr b
        jr c,f_dirin
        ld a,(chsaved)
        or a
        call z,iskey
        ld a,0
        jr z,ret_al
f_dirin:                        ; 07h
        call input
        jr ret_al

f_strout:                       ; 09h: DE = the string, to a $
        push de                 ; it is fetched in pieces
        ex de,hl
        ld de,BOUNCE
        ld bc,BNCLEN
        call umove
        ld hl,BOUNCE
        ld de,strbuf
        ld bc,BNCLEN
        ldir
        call ctlkeys
        ld hl,strbuf
        ld b,BNCLEN
so_1:   ld a,(hl)
        cp '$'
        jr z,so_end
        ld e,a
        push bc
        call conout1
        pop bc
        inc hl
        djnz so_1
        pop hl
        ld de,BNCLEN
        add hl,de
        ex de,hl
        jr f_strout
so_end: pop de
        xor a
        jp ret_al

f_const:                        ; 0Bh: a key is waiting, also while the input comes from a file, as on 2.20
        call ctlkeys
        jr z,cs_no
        ld a,0FFh
cs_no:  jp ret_al

f_bufin:                        ; 0Ah: DE = the buffer; its first byte: how many characters it holds
        push de
        ex de,hl
        ld de,BOUNCE
        ld bc,1
        call umove
        ld a,(BOUNCE)
        ld (le_max),a
        call redir
        rr b
        jr c,bi_file
        call editline
        jr bi_give
bi_file:                        ; from a file: up to CR, without the LF of the line before
        ld hl,linebuf
bi_1:   call input
        cp 10
        jr z,bi_1
        cp 13
        jr z,bi_2
        ld c,a
        ld a,(le_max)
        ld e,a
        ld a,l
        cp e
        jr z,bi_1               ; no room
        ld (hl),c
        inc hl
        ld e,c
        push hl
        call conout1
        pop hl
        jr bi_1
bi_2:   ld a,l
        ld (le_len),a
        ld e,13
        call conout1
bi_give:                        ; the count, the text, and CR when it fits
        ld a,(le_len)
        ld l,a
        ld h,linebuf / 256
        ld (hl),13
        ld e,a
        ld d,0
        ld a,(le_max)
        cp e
        jr z,bi_4
        inc de
bi_4:   ld (x_count),de
        ld a,(le_len)
        ld (onechar),a
        pop de
        inc de
        push de
        ld hl,onechar
        ld bc,1
        call umove
        pop de
        inc de
        ld (x_ptr),de
        ld hl,linebuf
        ld (linepos2),hl
bi_5:   call chunk
        jr z,bi_6
        push bc
        ld hl,(linepos2)
        ld de,BOUNCE
        ldir
        ld (linepos2),hl
        pop bc
        call give
        jr bi_5
bi_6:   xor a
        ret
