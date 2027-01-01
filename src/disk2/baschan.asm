; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; baschan.asm -- BASIC's files: OPEN, PRINT #, INPUT #, GET, PUT, LOC, LOF, EOF, CLOSE, SAVE, LOAD. Part of bank 2.
;
; A file's block, 265 bytes:
;   +0 the mode: 1 input, 2 output, 4 random, 80h SAVE; 0 closed
;   +1 the kernel's handle
;   +2 random: LEN less one
;   +3 input: the next byte, when +8 is not 0; 1Ah at the end, or where the file has one
;   +4 the device, 0 for ours
;   +5 input: how many bytes the buffer has, 0 = 256
;   +6 input: where in the buffer the last byte came from; output: how many bytes are there
;   +7 80h: a program as SAVE writes it, for BASIC
;   +8 input: 0: the next byte must still be fetched; else it is at +3. It is not fetched too early, for a file may be the keyboard
;   +9 256 bytes: the buffer, or the record that FIELD divides

BK_BUF  equ 9
EOFCHR  equ 1Ah

; H.GETP: HL = 4 behind a block. Out: HL = the block, A = its mode.
h_getp: dec hl
        dec hl
        dec hl
        dec hl
        ld a,(hl)
        and a
        ld iy,4
        jp chret

; H.NOFO: what follows AS n in OPEN: LEN = n for a random file. C = the mode, A is kept.
h_nofo: ld iy,0
        call chtop
        push af
        ld a,c
        cp 4
        ld bc,0100h
        jr nz,no_x
        ld a,(ix+3)             ; the device: with one of BASIC's the word LEN is a syntax error
        cp 9
        jr nc,no_x
        ei
        ld de,256
        call blanks
        cp 0FFh                 ; the word LEN
        jr nz,no_1
        inc hl
        ld a,(hl)
        cp 92h
        jp nz,synerr
        inc hl
        ld a,0EFh               ; =
        call expect
        ld ix,B_INTIDX
        call calb
        dec de
        ld a,d
        inc de
        or a
        jp nz,fcerr
no_1:   ld a,e
        dec a
        ld iy,(SECBUF)
        ld (iy-NV_RL),a
        ld bc,1
no_x:   pop af
        ret

; H.NULO: opens the file at (SECBUF). A = the device, E = the mode: 1, 2, 4, 8 append or 80h; HL = the block.
h_nulo: cp 9
        ret nc                  ; a device of BASIC's
        ld b,a
        ld a,e
        dec a
        and e
        ret nz
        ld a,e
        and 8Fh
        ret z
        ei
        push hl
        pop ix
        ld (ix+4),b
        push de
        call openchk
        pop de
        ld a,e
        push af                 ; [the mode]
        dec a
        jr z,nu_open            ; input: A = 0 becomes "no writing"
        cp 3
        jr z,nu_rnd
        cp 7
        jr z,nu_rnd
nu_new: xor a
        ld de,(SECBUF)
        ld bc,0044h
        call dos
        jr nu_got
nu_rnd: ld a,-1
nu_open:
        inc a
        ld de,(SECBUF)
        ld c,43h
        call dosq
        jr z,nu_got
        cp E_NOFIL
        jp nz,dos_e
        pop af
        push af
        cp 4
        jr z,nu_new             ; a random file is made
        ld a,E_NOFIL
        jp dos_e
nu_got: ld (ix+1),b
        xor a
        ld (ix+3),a
        ld (ix+5),a
        ld (ix+6),a
        ld (ix+7),a
        ld (ix+8),a
        ld iy,(SECBUF)
        ld a,(iy-NV_RL)
        ld (ix+2),a
        call isown
        jr z,nu_own             ; file 0: an error in what follows closes the handle
        ld (ix+0),1             ; another file stays open then, for input, also with APPEND
        ld b,0FFh
nu_own: ld de,CV_H1
        call keephandle
        pop af
        push af
        cp 8
        call z,append
        cp 1
        jr nz,nu_2
        call fill
        ld a,(ix+3)
        inc a
        jr nz,nu_1
        ld (ix+7),80h
nu_1:   call getsize
        ex de,hl
nu_2:   ld iy,(SECBUF)
        ld (iy-NV_H1),0FFh
        pop af
        cp 8
        jr nz,nu_3
        ld a,2
nu_3:   ld (ix+0),a
        ld (PTRFIL),ix
        ld b,(ix+3)
        ld iy,6
        jp chrethl

; The file's place goes to its first 1Ah, or to its end. Keeps A.
append: push af
ap_1:   call readblk
        ld a,h
        or l
        jr z,ap_x
        ld b,h
        ld c,l
        push hl
        call bufadr
        ld a,EOFCHR
        cpir
        pop hl
        jr nz,ap_1
        inc bc                  ; back over it and what is behind it
        xor a
        ld l,a
        ld h,a
        sbc hl,bc
        ld de,0FFFFh
        ld a,1
        call seek
ap_x:   pop af
        ret

; HL = the buffer of the block IX. Keeps the others.
bufadr: push ix
        pop hl
        push de
        ld de,BK_BUF
        add hl,de
        pop de
        ret
; Reads up to 256 bytes into the buffer. HL = how many; 0 at the end.
readblk:
        ld hl,256
readbuf:
        ex de,hl
        call bufadr
        ex de,hl
        ld b,(ix+1)
rd_48:  ld c,48h
        call dosq
        ret z
        ld hl,0
        cp E_EOF
        ret z
        jp dos_e
; +3 = the next byte, from the buffer or from the file's next 256.
nextbyte:
        inc (ix+6)
        ld a,(ix+6)
        cp (ix+5)
        jr z,fill
        call bufadr
        ld e,a
        ld d,0
        add hl,de
        ld a,(hl)
        jr fl_x
fill:   call readblk
        ld (ix+5),l
        ld (ix+6),0
        ld a,h
        or l
        ld a,EOFCHR
        jr z,fl_x
        ld a,(ix+BK_BUF)
fl_x:   ld (ix+3),a
        ld (ix+8),a             ; so a 0 that OPEN or EOF looks at is lost, as on the references: they keep the byte alone
        ret
; A = the next byte, which stays; Z: it is the end.
peek:   ld a,(ix+8)
        or a
        call z,nextbyte
        ld a,(ix+3)
        cp EOFCHR
        ret

; Out: DE:HL = the place. A, DE:HL as the function has them.
seek:   ld b,(ix+1)
        ld c,4Ah
        jp dos
where:  ld hl,0
        ld d,h
        ld e,l
        ld a,1
        jr seek
; DE:HL = the file's length; the place stays.
getsize:
        call where
        push de
        push hl
        ld hl,0
        ld d,h
        ld e,l
        ld a,2
        call seek
        ex de,hl
        ex (sp),hl              ; HL = the place's low half, [the length's high half]
        ex de,hl                ; DE = it; HL = the length's low half
        pop bc
        ex (sp),hl              ; HL = the place's high half
        ex de,hl
        push bc
        xor a
        call seek
        pop de
        pop hl
        ret

; H.INDS: A = the next byte; carry and 1Ah at the end.
h_inds: ei
        push hl
        pop ix
        ld a,(ix+0)
        dec a
        jp nz,moderr
        call peek
        scf
        jr z,in_1
        ld (ix+8),0
        or a
in_1:   ld iy,8
        jp chretall
; H.BAKU: the byte C is given back. BASIC goes on behind its own code for that.
h_baku: push hl
        pop ix
        ld (ix+8),c
        ld (ix+3),c
        inc hl
        inc hl
        inc hl
        ld iy,0
        call chtop
        ld (ix+0),41h
        ld (ix+1),6Eh
        ret

moderr: ld a,X_MODE
        jp raise

; H.FILO: a byte goes out: the high half of the last word that BASIC pushed.
h_filo: ei
        ld a,(hl)
        cp 2
        jr nz,moderr
        ld iy,10
        call chtop
        ld a,(ix-7)
        push hl
        pop ix
        push af
        call bufadr
        ld e,(ix+6)
        ld d,0
        add hl,de
        ld (hl),a
        inc (ix+6)
        call z,bufout
        pop af
        ld iy,10
        jp chretall
; The buffer is full. An error closes file 0, that of SAVE, at once: the prompt has nothing left to write then.
bufout: call isown
        call z,ownit
        ld hl,256
        call writebuf
        call isown
        ret nz
        ld (ix+0),2
        ld b,0FFh
        ld de,CV_H1
        jp keephandle
; Z: IX is the block of file 0. Keeps A.
isown:  ld de,-BK_BUF
        ld hl,(NULBUF)
        add hl,de
        push ix
        pop de
        or a
        sbc hl,de
        ret
; Writes HL bytes from the buffer.
writebuf:
        ex de,hl
        call bufadr
        ex de,hl
        ld b,(ix+1)
        ld c,49h
        jp dos

; H.NTFL: CLOSE. What is left goes out with a 1Ah behind it. When that fails the file stays open, but the next CLOSE writes no more; for file 0,
; that of SAVE, there is none, and it is closed at once.
h_ntfl: ei
        push hl
        pop ix
        ld a,(hl)
        ld (ix+0),4
        call isown
        call z,ownit
        cp 2
        jr nz,nt_1
        call bufadr
        ld e,(ix+6)
        ld d,0
        add hl,de
        ld (hl),EOFCHR
        ex de,hl
        inc hl
        call writebuf
nt_1:   call closeblk
        ld iy,6
        jp chrethl
; The block IX is closed, but for its handle, which goes to CV_H1: an error closes that. Keeps A.
ownit:  ld (ix+0),0
        ld b,(ix+1)
        ld de,CV_H1
        jp keephandle
closeblk:
        ld (ix+0),0
        ld hl,0
        ld (PTRFIL),hl
        ld iy,(SECBUF)
        ld (iy-NV_H1),0FFh
        ld b,(ix+1)
        ld c,45h
        jp dos

; BSAVE and BLOAD open file 0 by BASIC's own routine, for the hooks it calls. E = the mode. The handle goes to CV_H1. Out: IX = the block.
bopen:  ld hl,(SECBUF)          ; it wants the end of a statement at HL
        ld d,(hl)
        inc hl
        ld a,(hl)
        cp ':'
        ld a,d
        ld d,0
        jr nz,bo_1
        and 1Fh
        ld d,a                  ; the drive of the name, for H.NULO
bo_1:   ld bc,CV_ZERO - 1
        add hl,bc
        xor a
        ld ix,B_NULOPN
        call calb
        ld ix,(PTRFIL)
        jr ownit
; File 0, whose handle is in CV_H1, is closed by BASIC's own routine. What BLOAD has read may lie over the block: it stays, but for the mode.
bclose: ld hl,(NULBUF)
        ld de,-BK_BUF
        add hl,de
        push hl
        pop ix
        ld l,(ix+1)
        ld h,(ix+4)
        push hl
        push ix
        ld a,CV_H1
        call handle
        ld (ix+1),b
        ld (ix+0),4             ; nothing is left to write
        xor a
        ld (ix+4),a
        ld (NLONLY),a
        ld ix,B_CLOSF
        call calb
        pop ix
        pop hl
        ld (ix+1),l
        ld (ix+4),h
        ret

; H.EOF: -1 or 0.
h_eof:  ei
        push hl
        pop ix
        ld a,(hl)
        dec a
        jp nz,moderr
        call peek
        ld hl,0
        jr nz,ef_1
        dec hl
ef_1:   call 2F99h
        jr fnret
; IX = the block at HL, which BASIC looks up a second time, for H.GETP.
again:  ld b,h
        ld c,l
        ld hl,(FILTAB)
        xor a
ag_1:   ld e,(hl)
        inc hl
        ld d,(hl)
        inc hl
        ex de,hl
        or a
        sbc hl,bc
        ex de,hl
        jr z,block
        inc a
        jr ag_1
; IX = the block of file A.
block:  ld ix,B_FILBLK
        call calb
        push hl
        pop ix
        ret
; H.LOF: the length. H.LOC: the place, or the last record.
h_lof:  ei
        call again
        call getsize
lo_1:   call todouble
fnret:  ld iy,2
        jp chret
h_loc:  ei
        call again
        call where
        ld a,(ix+0)
        cp 4
        jr nz,lo_1
        ld c,(ix+2)
        inc c
        jr z,lo_3
        ld b,32                 ; DE:HL / C
        xor a
lo_2:   add hl,hl
        rl e
        rl d
        rla
        jr c,lo_4
        cp c
        jr c,lo_5
lo_4:   sub c
        inc l
lo_5:   djnz lo_2
        or a
        jr z,lo_1
        inc l                   ; a last record that is not whole counts
        jr nz,lo_1
        inc h
        jr nz,lo_1
        inc de
        jr lo_1
lo_3:   ld bc,255               ; / 256
        add hl,bc
        jr nc,lo_6
        inc de
lo_6:   ld l,h
        ld h,e
        ld e,d
        ld d,0
        jr lo_1

; H.DGET: GET (bit 7 of C) and PUT. HL = the block. The text is on BASIC's stack.
h_dget: ei
        ld iy,6
        call chtop
        ld a,c                  ; zerobas's BASIC, as the first of MS-BASIC, has the verb here: 91h GET, 06h PUT
        cp 06h
        jr z,dg_v
        cp 91h
        jr z,dg_v
        ld a,(ix-1)             ; BASIC 2.0 to 4.0 have pushed it: 00h GET, 80h PUT
        cpl
        ld c,a
dg_v:
        ld e,(ix+2)
        ld d,(ix+3)
        push de
        push hl
        push bc                 ; [the verb] [the block]
        ld a,(hl)
        cp 4
        jp nz,moderr
        ld l,(ix-4)
        ld h,(ix-3)
        call blanks
        cp ','
        jr z,dg_num
        call endstmt
        pop bc
        pop ix
        jr dg_go
dg_num: inc hl
        call frmevl             ; what stands behind it is wrong only when the record is read or written: BASIC sees it then
        push hl                 ; [the text]
        call recnum
        ld a,h
        or l
        or d
        or e
        jp z,fcerr
        ld a,h
        or l
        jr nz,dg_1
        dec de
dg_1:   dec hl
        inc d
        dec d
        jr z,dg_5
        pop bc                  ; beyond any file
        pop bc
        ld a,c
        rla
        ld a,X_EOF
        jp c,raise
        ld a,66                 ; Disk full
        jp raise
dg_5:   pop af                  ; the text
        pop bc                  ; the verb
        pop ix
        push af
        push bc
        ld a,(ix+2)
        inc a
        jr nz,dg_2
        ld d,e                  ; * 256
        ld e,h
        ld h,l
        ld l,0
        jr dg_4
dg_2:   push hl
        pop bc
        push de
        pop iy                  ; IY:BC = the record less one
        ld hl,0
        ld d,h
        ld e,l
        scf
        adc a,a                 ; the last 1 that comes out ends the loop
dg_lp:  push af
        add hl,hl
        rl e
        rl d
        pop af
        push af
        jr nc,dg_3
        add hl,bc
        ex de,hl
        push bc
        push iy
        pop bc
        adc hl,bc
        pop bc
        ex de,hl
dg_3:   pop af
        add a,a
        jr nz,dg_lp
dg_4:   xor a
        call seek
        pop bc
        pop hl
dg_go:  push hl                 ; [the text]
        ld l,(ix+2)
        ld h,0
        inc hl                  ; HL = LEN
        ld a,c
        rla
        jr nc,dg_put
        call readbuf            ; where the file ends in this record, the rest stays as it was
        ld a,h
        or l
        ld a,X_EOF
        jp z,raise
        jr dg_x
dg_put: call writebuf
dg_x:   ld hl,0
        ld (PTRFIL),hl
        pop hl
        pop de
        xor a
        ld iy,6
        jp chret

; --- programs ---

; H.BINS: SAVE without A: FFh, then the program as it lies in memory. No 1Ah.
h_bins: ei
        push hl
        ld ix,(PTRFIL)
        call ownit
        ld (ix+BK_BUF),0FFh
        ld hl,1
        call writebuf
        call linenums
        ld hl,(VARTAB)
        ld de,(TXTTAB)
        or a
        sbc hl,de
        ld b,(ix+1)
        ld c,49h
        call dos
        call bclose
        pop hl
        jp fnret

; RUN puts a line's address behind GOTO and the like: 0Dh and the address of the 0 before that line. Each becomes a line number again, 0Eh and the
; number, for the file will be read at another address or into other lines. Changes all but IX and IY.
linenums:
        ld hl,(TXTTAB)
ln_1:   ld a,(hl)               ; the link to the next line; 0: there is none
        inc hl
        or (hl)
        ret z
        ld bc,3                 ; that link's second half, and the line's number
        add hl,bc
ln_2:   ld a,(hl)
        inc hl
        or a
        jr z,ln_1
        cp '"'
        jr z,ln_str
        cp 84h                  ; DATA: plain text up to a colon that is not in a string
        jr z,ln_dat
        cp 8Fh                  ; REM: up to the line's end
        jr z,ln_rem
        cp 20h
        jr nc,ln_2
        cp 0Bh
        jr c,ln_2
        ld bc,2                 ; 0Bh, 0Ch, 0Eh, 1Ch: a number of two bytes
        cp 0Dh
        jr z,ln_adr
        jr c,ln_add
        cp 0Eh
        jr z,ln_add
        cp 1Ch
        jr z,ln_add
        dec c                   ; 0Fh: of one
        cp 0Fh
        jr z,ln_add
        ld c,4
        cp 1Dh
        jr z,ln_add
        ld c,8
        cp 1Fh
        jr nz,ln_2              ; 11h to 1Ah: the digits 0 to 9, nothing behind them
ln_add: add hl,bc
        jr ln_2
ln_adr: dec hl
        ld (hl),0Eh
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)
        inc de                  ; behind the 0 and the link
        inc de
        inc de
        ld a,(de)
        ld b,a
        inc de
        ld a,(de)
        ld (hl),a
        dec hl
        ld (hl),b
        inc hl
        inc hl
        jr ln_2
ln_str: ld a,(hl)
        inc hl
        or a
        jr z,ln_1
        cp '"'
        jr nz,ln_str
        jr ln_2
ln_rem: ld a,(hl)
        inc hl
        or a
        jr nz,ln_rem
        jr ln_1
ln_dat: ld c,0                  ; bit 0: in a string
ln_d1:  ld a,(hl)
        inc hl
        or a
        jr z,ln_1
        cp '"'
        jr nz,ln_d2
        inc c
ln_d2:  cp ':'
        jr nz,ln_d1
        bit 0,c
        jr nz,ln_d1
        jr ln_2

; H.BINL: LOAD, RUN and MERGE of such a file, which is open. It ends as the line CLEAR, or RUN, typed in direct mode.
h_binl: ei
        ld iy,0
        call chtop
        ld a,(ix+2)             ; F: Z means MERGE
        ld ix,(PTRFIL)
        call ownit
        and 40h
        ld a,X_MODE
        jp nz,raise
        call getsize
        ld a,d
        or e
        jr nz,bn_om
        dec hl
        push hl                 ; [the program's length]
        ld de,(TXTTAB)
        add hl,de
        jr c,bn_om
        ex de,hl
        ld hl,-256
        add hl,sp
        or a
        sbc hl,de
        jr c,bn_om
        push de                 ; [its end]
        ld hl,1
        ld de,0
        xor a
        call seek
        pop hl
        ex (sp),hl
        ld a,h
        or l
        jr z,bn_1
        ld de,(TXTTAB)
        ld b,(ix+1)
        ld c,48h
        call dos
bn_1:   pop hl
        ld (VARTAB),hl
        call closeblk
        ld de,(TXTTAB)
        ld ix,B_LINKER
        call calb
        ld a,(FILNAM)
        inc a
        ld a,8Ah                ; RUN
        jr z,bn_2
        ld a,92h                ; CLEAR
bn_2:   ld hl,0
        ld (BUF + 2),hl
        ld (BUF + 4),hl
        dec hl
        ld (CURLIN),hl
        ld hl,BUF + 1
        ld (hl),a
        dec hl
        ld (hl),':'
        jp loadend
bn_om:  ld a,X_OM
        jp raise
