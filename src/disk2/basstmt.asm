; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; basstmt.asm -- the statements: FILES, KILL, NAME, DSKF, DSKI$, DSKO$, and CALL with CHDIR, CHDRV, MKDIR, RMDIR, RAMDISK and FORMAT. Part of bank 2.

FIBLEN  equ 64
F_NAME  equ 1                   ; in a FIB: the name, 13 bytes
F_ATTR  equ 14
F_TIME  equ 15
F_DATE  equ 17
F_SIZE  equ 21
A_DIR   equ 10h

; IX = a FIB on the stack: below the caller's return address. The statement's end takes it away. Changes AF, HL.
newfib: pop hl
        ld ix,-FIBLEN
        add ix,sp
        ld sp,ix
        jp (hl)

; --- CALL ---

; PROCNM = the name, HL = the text behind it. Carry: not ours. In the DOS 1 mode of a turbo R (dos1.asm) none is: there is no kernel.
h_stmt: ld a,(DOSVER)
        or a
        scf
        ret z
        push hl
        ld hl,stmttab
st_1:   ld de,PROCNM
st_2:   ld a,(de)
        cp (hl)
        jr nz,st_3
        inc de
        inc hl
        or a
        jr nz,st_2
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        ex (sp),hl
        ei
        ret                     ; to the statement: HL = the text
st_3:   xor a                   ; behind the name's 0 and the address
st_4:   cp (hl)
        inc hl
        jr nz,st_4
        inc hl
        inc hl
        ld a,(hl)
        or a
        jr nz,st_1
        pop hl
        scf
        ret
stmttab:
        db "SYSTEM",0
        dw c_system
        db "CHDIR",0
        dw c_chdir
        db "CHDRV",0
        dw c_chdrv
        db "MKDIR",0
        dw c_mkdir
        db "RMDIR",0
        dw c_rmdir
        db "RAMDISK",0
        dw c_ramdisk
        db "FORMAT",0
        dw c_format
        db 0

c_chdir:
        call nameparen
        push hl
        ld c,5Ah
        jr mk_1
c_mkdir:
        call nameparen
        push hl
        ld bc,1000h + 44h
        xor a
mk_1:   ld de,(SECBUF)
        call dos
        pop hl
        jp stmtend

c_chdrv:
        call nameparen
        push hl
        ld hl,(SECBUF)
        ld a,(hl)
        inc hl
        and 0DFh
        sub 'A' - 1
        jr z,cv_bad
        ld e,a
        ld a,(hl)
        cp ':'
        jr nz,cv_bad
        inc hl
        ld a,(hl)
        or a
        jr nz,cv_bad
        ld a,e
        call needdrive
        dec e
        ld c,0Eh
        call bsys
        pop hl
        jp stmtend
cv_bad: ld a,X_DRIVE
        jp raise

c_rmdir:
        call nameparen
        push hl
        call newfib
        ld de,(SECBUF)
        ld bc,1000h + 40h
        call dos
rdr_1:   ld a,(ix+F_ATTR)      ; files are passed by, and only files is an error
        and A_DIR
        jr nz,rdr_2
        ld c,41h
        call dosq
        jr z,rdr_1
        cp E_NOFIL
        jp nz,dos_e
        ld a,74
        jp raise
rdr_2:   call delfib
        ld c,41h
        call dosq
        jr z,rd_3
rd_end: cp E_NOFIL              ; the search is over: A = why
        jp nz,dos_e
        ld hl,FIBLEN
        add hl,sp
        ld sp,hl
        pop hl
        jp stmtend
fibdone:                        ; the same for KILL, NAME and COPY, which are hooks
        cp E_NOFIL
        jp nz,dos_e
        ld hl,FIBLEN
        add hl,sp
        ld sp,hl
        pop hl
        jp stmtret
rd_3:   ld a,(ix+F_ATTR)
        and A_DIR
        jr nz,rdr_2
        ld c,41h                ; a file between them stays
        call dosq
        jr z,rd_3
        jr rd_end
delfib: push ix
        pop de
        ld c,4Dh
        jp dos

; RAMDISK([kilobytes] [,variable])
c_ramdisk:
        ld a,'('
        call expect
        call blanks
        ld bc,0FFFFh
        cp ','
        jr z,ra_1
        call frmevl
        push hl
        call magnitude
        jp c,overflow
        ld a,d
        or e
        jp nz,overflow
        bit 7,h
        jp nz,overflow
        ld a,h
        or l
        jr z,ra_0
        bit 7,b
        jp nz,fcerr
ra_0:   ld b,h
        ld c,l
        pop hl
ra_1:   push bc                 ; [the size, FFFFh: none]
        call blanks
        ld de,0
        cp ','
        jr nz,ra_2
        inc hl
        call getvar
        jp z,tmerr
ra_2:   push af                 ; [the variable's type]
        push de                 ; [and its place, or 0]
        call closeparen
        pop de
        pop af
        ex (sp),hl              ; [the text]
        push af
        push de
        ld a,h
        and l
        inc a
        jr z,ra_9
        IF KERNEL = 0231h
        ld de,15                ; kilobytes to segments of 16, upwards
        add hl,de
        ld b,4
ra_3:   srl h
        rr l
        djnz ra_3
        ld a,h
        or a
        ELSE
; Kilobytes to segments of 16: the number is halved four times. A 1 that falls out on the way makes it as many as there are, but for a number
; that has become 0, so 1, 2, 4 and 8 make none. That is what 2.20 does (evidence/dos2k_basic_220.out, ramdisk3).
        ld b,4
        ld c,0
ra_3:   srl h
        rr l
        jr nc,ra_4
        ld a,h
        or l
        jr z,ra_4
        inc c
ra_4:   djnz ra_3
        ld a,c
        or h
        ENDIF
        ld a,l
        jr nz,ra_5
        inc l
        jr nz,ra_6
ra_5:   ld a,0FEh
ra_6:   ld b,a
        ld c,68h
        call dos
ra_9:   pop de
        ld a,d
        or e
        jr z,ra_x
        push de
        ld bc,0FF68h
        call bsys
        ld l,b
        ld h,0
        add hl,hl
        add hl,hl
        add hl,hl
        add hl,hl
        pop de
        pop af
        cp 2
        jr nz,ra_7
        ex de,hl
        ld (hl),e
        inc hl
        ld (hl),d
        jr ra_y
ra_7:   push af
        push de
        ld de,0
        call todouble
        pop de
        pop af
        ld c,a
        ld b,0
        ld hl,DAC
        ldir
        jr ra_y
ra_x:   pop af
ra_y:   pop hl
        jp stmtend
overflow:
        ld a,X_OVER
        jp raise

; --- FORMAT ---

; The questions of CALL FORMAT and of the BIOS's FORMAT. An error is printed as MSX-DOS words it; it is none of BASIC's.
h_form: ei
        jp format
c_format:
        call endstmt
        push hl
        call format
        pop hl
        jp stmtend

format: ld hl,fo_t1             ; "Drive name? (A,B,...) "
        call print
        ld a,(DRIVES)
        ld b,a
        ld a,'A'
        jr fo_2
fo_1:   push af
        ld a,','
        call CHPUT
        pop af
fo_2:   call CHPUT
        inc a
        djnz fo_1
        ld hl,fo_t2
        call print
fo_d:   call key
        jp c,fo_a0
        and 0DFh
        ld c,a
        sub 'A'
        ld b,a
        ld a,(DRIVES)
        dec a
        cp b
        jr c,fo_d               ; another key: nothing happens
        ld a,c
        call CHPUT
        inc b
        push bc                 ; [B = the drive]
        call crlf
        xor a
        ld c,67h
        call dosq               ; B, HL = the choices
        jr nz,fo_e1
        ld a,h
        or l
        ld a,1
        jr z,fo_6
fo_4:   ld a,b
        push bc
        call RDSLT
        pop bc
        ei
        or a
        jr z,fo_5
        call CHPUT
        inc hl
        jr fo_4
fo_5:   ld hl,fo_t3
        call print
fo_k:   call key
        jr c,fo_a1
        cp '1'
        jr c,fo_k
        cp '9' + 1
        jr nc,fo_k
        call CHPUT
        sub '0'
fo_6:   push af
        call crlf
        ld hl,fo_t4
        call print
        call key
        jr c,fo_a2
        call crlf
        call room
        ex de,hl                ; DE = its length, HL = the memory
        pop af
        pop bc
        ld c,67h
        call dosq
        ld hl,fo_t5
        jr z,fo_p
fo_e:   ld b,a
        ld de,(SECBUF)
        ld c,66h
        call bsys
        ld hl,(SECBUF)
        jr fo_p
fo_e1:  pop bc
        jr fo_e
fo_a2:  pop af
fo_a1:  pop bc
fo_a0:  call crlf
        ld hl,fo_t6
fo_p:   call print
        jp crlf
fo_t1:  db "Drive name? (",0
fo_t2:  db ") ",0
fo_t3:  db "? ",0
fo_t4:  db "Strike a key when ready ",0
fo_t5:  db "Format complete",0
fo_t6:  db "Aborted",0
; A = a new key. Carry: CTRL + STOP or CTRL + C, which end the dialogue.
key:    call KILBUF
        call CHGET
        cp 3
        scf
        ret z
        or a
        ret
crlf:   push af
        ld a,13
        call CHPUT
        ld a,10
        call CHPUT
        pop af
        ret

; DE = the free memory behind BASIC's arrays, HL = how much, 256 bytes from the stack: 0 when there is none.
room:   ld hl,-256
        add hl,sp
        ld de,(STREND)
        or a
        sbc hl,de
        ret nc
        ld hl,0
        ret

; --- sectors ---

; DSKF(drive): the free clusters. The argument is in DAC, a value of any type.
h_dskf: ld ix,B_CONINT
        call calb
        call needdrive
        push de
        call newfib             ; (32 bytes are used)
        ld l,(ix+FIBLEN)
        push ix
        pop de
        ld c,31h                ; a disk error comes back from this one
        call dos
        ld hl,FIBLEN
        add hl,sp
        ld sp,hl
        pop de
        ld c,1Bh
        call dosq               ; A = the sectors of a cluster, or an error: 80h and more
        or a
        jp m,dos_e
        call toint
        ld de,0
        jp fnend

; DE = a drive, 0 the current one: an error when it is none.
bytedrive:
        ld a,d
        or a
        jp nz,fcerr
        ld a,e
        jp needdrive
; "drive,sector" at HL. Out: L = the drive, 0 for A:, DE = the sector; on the stack below the return address: the text behind.
drvsec: call frmqnt
        call bytedrive
        push de
        ld a,','
        call expect
        call frmqnt
        pop bc
        ex (sp),hl              ; [the text]
        push hl                 ; [the return address]
        ld a,c
        dec a
        ld l,a
        ret p
        push de
        ld c,19h
        call bsys
        pop de
        ld l,a
        ret
; One sector, by the function A, from or to (SECBUF). L = the drive, 0 for A:.
sector: push af
        push de
        push hl
        IF KERNEL = 0231h
        ld e,l                  ; 2.31 looks at the disk first: one without a format is an error, whatever the sector
        inc e
        ld hl,-32
        add hl,sp
        ld sp,hl
        ex de,hl
        ld c,31h
        call dos
        ld hl,32
        add hl,sp
        ld sp,hl
        ENDIF
        ld c,57h
        call bsys
        pop hl
        pop bc
        pop af
        push de                 ; [the transfer address]
        push bc
        push hl
        push af
        ld de,(SECBUF)
        ld c,1Ah
        call bsys
        pop af
        pop hl
        pop de
        ld h,1
        ld c,a
        call dosq
        pop de
        push af
        ld c,1Ah
        call bsys
        pop af
        ret z
        jp dos_e

; DSKI$(drive,sector): reads into (SECBUF), and is an empty string.
h_dski: ei
        call chrgtr
        ld a,'('
        call expect
        call drvsec
        ex (sp),hl
        ld a,')'
        call expect
        ex (sp),hl
        ld a,2Fh
        call sector
        ld hl,DAC + 4
        ld (DAC + 2),hl
        ld (hl),0
        ld a,3
        ld (VALTYP),a
        pop de
        jp fnend
; DSKO$ drive,sector
h_dsko: ei
        call drvsec
        ld a,30h
        call sector
        pop hl
        jp stmtret

; H.PHYD, the BIOS's PHYDIO: the driver of the drive A, 0 for A:, does it, with all registers as they are.
h_phyd: push hl
        push de
        push bc
        push af
        ld hl,DRVTBL
        ld b,4
        ld c,a
ph_1:   ld a,(hl)               ; an interface: its drives, its slot
        or a
        jr z,ph_no
        ld a,c
        cp (hl)
        jr c,ph_2
        sub (hl)
        ld c,a
        inc hl
        inc hl
        djnz ph_1
ph_no:  pop af
        pop bc
        pop de
        pop hl
        ld a,12
        scf
        ret
ph_2:   inc hl
        ld d,(hl)
        ld e,c                  ; the drive's number there
        push de
        pop iy
        pop hl                  ; F as the caller gave it
        ld h,e
        push hl
        pop af
        pop bc
        pop de
        pop hl
        push af
        ld a,(MSXVER)
        cp 3
        jr nc,ph_tr
        pop af
        ld ix,4010h
        jp CALSLT
ph_tr:  call GETCPU             ; a turbo R: on the Z80, as every driver call. Both routines keep the other registers
        pop ix
        push af                 ; [the processor]
        push ix
        xor a
        call CHGCPU
        pop af
        ld ix,4010h
        call CALSLT
        pop ix
        push af
        push ix
        pop af
        call CHGCPU
        pop af
        ret

; --- FILES and LFILES ---

; A = 1: LFILES. HL = the text.
h_file: ei
        ld b,0
        dec a
        jr nz,fi_0
        inc b
fi_0:   push bc                 ; [B = the printer, C = ,L]
        call blanks
        cp ','
        jr z,fi_none
        or a
        jr z,fi_none
        cp ':'
        jr z,fi_none
        call nameexp
        jr fi_1
fi_none:
        ex de,hl
        ld hl,(SECBUF)
        ld (hl),0
        ex de,hl
fi_1:   call blanks
        pop bc
        ld c,0
        cp ','
        call nz,endstmt         ; what stands behind the ,L is wrong only when the list is there
        cp ','
        jr nz,fi_2
        inc hl
        call blanks
        cp 'L'
        jp nz,synerr
        inc hl
        inc c
fi_2:   push hl                 ; [the text]
        push bc
        call newfib
        ld a,(TTYPOS)           ; a new line when PRINT's column is not 0, also on the printer (evidence: probes/basic/answers/filescolumn.bas)
        or a
        call nz,fi_nl
        ld de,(SECBUF)
        ld bc,1000h + 40h
        call dos
        ld a,(ix+F_ATTR)        ; the name of a directory: what is in it
        and A_DIR
        jr z,fi_4
        ld de,(SECBUF)
        ld bc,005Bh
        call bsys             ; without * or ?
        ld a,b
        and 28h
        cp 8                    ; b3 without b5; .. has none of its own
        jr z,fi_3
        bit 6,b
        jr z,fi_4
fi_3:   ex de,hl
        ld (hl),'\'
        inc hl
        ld (hl),0
        ld de,(SECBUF)
        ld bc,1000h + 40h
        call dos
fi_4:   ld a,(ix+25)            ; the first line: the directory
        add a,'A' - 1
        call fi_out
        ld a,':'
        call fi_out
        ld a,'\'
        call fi_out
        push ix                 ; the path of what was found
        call newfib
        push ix
        pop de
        ld c,5Eh
        call dos
        ld c,(ix+FIBLEN)
        ld b,(ix+FIBLEN + 1)
        push bc
        pop ix
        push de                 ; HL = its last item
        ld a,l
        sub e
        jr z,fi_7               ; the root
        dec hl
        ld (hl),0
        ex de,hl
fi_6:   ld a,(hl)
        or a
        jr z,fi_7
        call fi_out
        inc hl
        jr fi_6
fi_7:   pop de
        ld hl,FIBLEN + 2
        add hl,sp
        ld sp,hl
        call fi_nl
fi_lp:  bit 0,(ix+FIBLEN)
        jr nz,fi_long
        call fi_nam             ; a name, and behind it a blank, or a new line when there is no place for another
        call fi_col
        or a
        jr z,fi_next
        add a,13
        ld c,a
        call fi_prt
        ld a,80
        jr nz,fi_8
        ld a,(LINLEN)
fi_8:   dec a
        cp c
        jr c,fi_9
        ld a,' '
        call fi_out
        jr fi_next
fi_9:   call fi_nl
        jr fi_next
fi_long:
        call fi_nam
        ld a,' '
        call fi_out
        ld hl,fi_att
        ld b,5
fi_10:  ld a,(ix+F_ATTR)
        and (hl)
        inc hl
        ld a,(hl)
        inc hl
        jr nz,fi_11
        ld a,'-'
fi_11:  call fi_out
        djnz fi_10
        call fi_size
        call fi_nl
fi_next:
        ld c,41h
        call dosq
        jr z,fi_lp
        cp E_NOFIL
        jp nz,dos_e
        ld hl,FIBLEN + 2
        add hl,sp
        ld sp,hl
        pop hl
        jp finret
fi_att: db 10h,'d',1,'r',2,'h',4,'s',20h,'a'

; NZ: to the printer. Changes AF.
fi_prt: ld a,(ix+FIBLEN + 1)
        or a
        ret
; A = the column, from 0.
fi_col: call fi_prt
        ld a,(LPTPOS)
        ret nz
        ld a,(CSRX)
        dec a
        ret
fi_nl:  call fi_prt
        jr nz,fi_nlp
        push ix
        ld ix,B_CRDO
        call calb
        pop ix
        ret
fi_nlp: ld a,13
        call fi_out
        ld a,10
; Prints A. Changes AF.
fi_out: rst 18h                 ; OUTDO, as 2.20; the printer by PRTFLG, which BASIC has set
        ret
; The name, as 8 and 3 characters with a point between them.
fi_nam: push ix
        pop de
        inc de
        ld hl,(SECBUF)
        ld a,(de)
        cp '.'
        jr z,fn_dot
        ld c,5Ch
        call bsys
        ld b,8
        call fn_1
        ld a,(hl)
        cp ' '
        jr z,fn_2
        ld a,'.'
fn_2:   call fi_out
        ld b,3
fn_1:   ld a,(hl)
        inc hl
        call fi_out
        djnz fn_1
        ret
fn_dot: ld b,12                 ; . and ..
fn_3:   ld a,(de)
        or a
        jr z,fn_5
        call fi_out
        inc de
        djnz fn_3
        ret
fn_5:   ld a,' '                ; B blanks
        call fi_out
        djnz fn_5
        ret
; The size, in 11 places.
fi_size:
        ld a,' '
        call fi_out
        ld l,(ix+F_SIZE)
        ld h,(ix+F_SIZE + 1)
        ld e,(ix+F_SIZE + 2)
        ld d,(ix+F_SIZE + 3)
        ld b,0                  ; the digits, last first, on the stack
fs_1:   push bc
        ld b,32
        xor a
fs_2:   add hl,hl
        rl e
        rl d
        rla
        cp 10
        jr c,fs_3
        sub 10
        inc l
fs_3:   djnz fs_2
        pop bc
        add a,'0'
        push af
        inc b
        ld a,h
        or l
        or d
        or e
        jr nz,fs_1
        ld a,10
        sub b
        ld c,b
        ld b,a
        call fn_5
fs_4:   pop af
        call fi_out
        dec c
        jr nz,fs_4
        ret

; --- KILL and NAME ---

h_kill: ei
        call nameexp
        call isend
        jp nz,stmtret           ; text behind the name: nothing is done, and BASIC finds it
        push hl
        call newfib
        ld de,(SECBUF)
        ld bc,0040h
        call dos
ki_1:   call delfib
        ld c,41h
        call dosq
        jr z,ki_1
fibflush:                       ; the disk has the change at once, so an error comes now, also of another drive's change, as on 2.20
        push af
        call flushq
        jp nz,dos_e
        pop af
        jp fibdone

; NAME old AS new. The old name is looked up before the rest is read.
h_name: ei
        call nameexp
        push hl                 ; [the text, above the FIB]
        call newfib
        ld de,(SECBUF)
        ld bc,0040h
        call dos
        ld l,(ix+FIBLEN)
        ld h,(ix+FIBLEN + 1)
        call isas
        jp nz,synerr
        push ix
        call nameexp            ; the new one takes the old one's place
        pop ix
        ld (ix+FIBLEN),l
        ld (ix+FIBLEN + 1),h
        ld de,(SECBUF)
        ld bc,005Bh
        call bsys
        ld a,c
        call needdrive          ; a drive that is not there is an error of its own
nm_1:   ld hl,(SECBUF)
        push ix
        pop de
        ld c,4Eh
        call dos
        ld c,41h
        call dosq
        jr z,nm_1
        jr fibflush

; Z: AS is at HL, and HL goes behind it.
isas:   call blanks
        and 0DFh
        cp 'A'
        ret nz
        inc hl
        call blanks             ; A S is AS too
        and 0DFh
        cp 'S'
        ret nz
        inc hl
        ret
