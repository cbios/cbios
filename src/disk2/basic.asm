; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; basic.asm -- Disk BASIC 2, bank 2 of the ROM: what BASIC's hooks, CALL statements and Disk BASIC's own start do. It uses the kernel as any
; program does, by calls of $F37D: files are handles, names are paths. What it must do was measured on kernel 2.20: evidence/dos2k_basic_220.out,
; probes/dos2/dos2basic.py. How the hooks are called and must return is in disk/docs/hooks and disk/docs/overview.
;
; Page 0 is the main ROM, page 1 this ROM, pages 2 and 3 are BASIC's memory. A FIB lies on the stack: a statement's end and an error give it back.

        include "equates.inc"
        include "resident.inc"

; BASIC's own places: published in the MSX2 Technical Handbook, but for the three at the end (disk/inc/disk-equates.inc says how those are known)
B_ERROR   equ 406Fh             ; the error E
READYR    equ 409Bh             ; the prompt
B_NEWSTT  equ 4601h             ; the next statement, from HL
B_CHRGTR  equ 4666h
B_FRMEVL  equ 4C64h
B_GETBYT  equ 521Ch
B_FILEVL  equ 6A0Eh             ; a file name's device: A = up to 8 for a drive; it raises the error for one it does not know
B_FRMQNT  equ 542Fh             ; an address, -32768 to 65535
B_DACADR  equ 5432h             ; the same of the number in DAC
B_CONINT  equ 521Fh             ; the value in DAC as a byte: A, E, and D = 0. Its errors: Type mismatch, Overflow, Illegal function call
B_INTIDX  equ 4756h             ; a number from 0 to 32767, to DE
B_PTRGET  equ 5EA4h
B_STRINI  equ 6627h
B_FRESTR  equ 67D0h
B_LINKER  equ 4253h             ; the lines' links from DE on
B_NULOPN  equ 6AFAh             ; opens file A, D = the device, E = the mode
B_FILBLK  equ 6A6Dh             ; HL = the block of file A
B_CLOSF   equ 6B24h             ; closes file A
B_FINPRT  equ 4AFFh             ; output goes to the screen again
B_CRDO    equ 7328h             ; a new line
B_CLSALL  equ 6C1Ch             ; closes every file
B_VERSION equ 7D31h             ; prints BASIC's own first lines
B_RUNLINE equ 4173h             ; runs the text behind HL as a typed line
R_BSAVE   equ 6E95h             ; where the name's evaluation returns to in BSAVE
R_BLOAD   equ 6EC9h             ; and in BLOAD
CALSLT  equ 001Ch
RDSLT   equ 000Ch
ENASLT  equ 0024h
LDIRMV  equ 0059h
LDIRVM  equ 005Ch
ERAFNK  equ 00CCh
TOTEXT  equ 00D2h
KILBUF  equ 0156h
LPTPOS  equ 0F415h
CURLIN  equ 0F41Ch
VALTYP  equ 0F663h
TEMPPT  equ 0F678h
DSCTMP  equ 0F698h
STREND  equ 0F6C6h
ARYTAB  equ 0F6C4h
NLONLY  equ 0F87Ch             ; not 0 while BASIC reads a program: then it does not close file 0
VARTAB  equ 0F6C2h
DAC     equ 0F7F6h
ARG     equ 0F847h
PTRFIL  equ 0F864h
FILNAM  equ 0F866h
PROCNM  equ 0FD89h
SAVENT  equ 0FCBFh

; errors
X_SYNTAX  equ 2
X_FC      equ 5
X_OVER    equ 6
X_OM      equ 7
X_TYPE    equ 13
X_FIELD   equ 50
X_FNUM    equ 52
X_NOFILE  equ 53
X_OPEN    equ 54
X_EOF     equ 55
X_NAME    equ 56
X_NOTOPEN equ 59
X_MODE    equ 61
X_DRIVE   equ 62

        include "common.asm"
        db 2                    ; the bank
        jp h_dskf
        jp h_dski
        jp h_dsko
        jp h_name
        jp h_kill
        jp h_copy
        jp h_file
        jp h_lset
        jp h_rset
        jp h_fiel
        jp h_mki
        jp h_mks
        jp h_mkd
        jp h_cvi
        jp h_cvs
        jp h_cvd
        jp h_getp
        jp h_nofo
        jp h_nulo
        jp h_ntfl
        jp h_bins
        jp h_binl
        jp h_dget
        jp h_filo
        jp h_inds
        jp h_loc
        jp h_lof
        jp h_eof
        jp h_baku
        jp h_pard
        jp h_node
        jp h_errp
        jp h_form
        jp h_phyd
        jp h_stmt
        jp dbasic
        jp bsl
        jp h_abort

; --- the ways back to BASIC ---

; Every one returns through the inter-slot call that came here, so that the subslot register is as the caller had it: a program that wants RAM
; in all four pages sets it itself (evidence/subslot_probe.py). SP is as at the start, unless a line says otherwise.

; The end of a CALL statement: HL = the text behind it, no carry.
stmtend:
        or a
binend: ei                      ; BSAVE's and BLOAD's too: their hooks have no word of BASIC's on the stack
        ret

; LOAD's end: BASIC goes on with the text in BUF, a RUN or a CLEAR, which set the stack anew.
loadend:
        ei
        call frame
        ld l,a
        ld h,0
        add hl,sp
        dec hl                  ; the inter-slot call's return word
        ld (hl),high B_NEWSTT
        dec hl
        ld (hl),low B_NEWSTT
        ld hl,BUF
        ret

; A statement's hook is done: HL = the text behind the statement. It goes back to whoever called the statement: BASIC's loop, or a program's
; own machine code (evidence/stmtcall_probe.out). BASIC's own return word goes.
finret: call finprt
stmtret:
        ex de,hl
        ei
; A function's value is in DAC. DE = BASIC's HL.
fnend:  ex de,hl
        ld iy,2
        jr chret

; A = the bytes the hook's inter-slot call has on the stack: 6, 14 when this ROM's slot is expanded. Changes F.
frame:  ld a,(MASTER)
        rla
        sbc a,a
        and 8
        add a,6
        ret

; A channel hook's return: IY = how many bytes of BASIC's stack go, below the call's frame. AF, BC, DE and HL reach BASIC.
chret:  exx
        push af
        call frame
        add a,2                 ; and AF
        ld c,a
        ld b,0
        ld hl,-1
        add hl,sp
        add hl,bc
        push iy
        pop de
        ex de,hl
        add hl,de
        ex de,hl
        lddr
        ex de,hl
        inc hl
        ld sp,hl
        pop af
        exx
        ret
; IX = the first word that BASIC keeps, when IY bytes go. To be called from where the stack is as the hook found it. Keeps the others but IX.
chtop:  push af
        push de
        ld ix,6
        add ix,sp
        push iy
        pop de
        add ix,de
        call frame
        ld e,a
        ld d,0
        add ix,de
        pop de
        pop af
        ret
; chret with the registers that BASIC had pushed itself: BC, DE and HL, or HL alone.
chretall:
        call chtop
        ld c,(ix-6)
        ld b,(ix-5)
        ld e,(ix-4)
        ld d,(ix-3)
        jr ch_hl
chrethl:
        call chtop
ch_hl:  ld l,(ix-2)
        ld h,(ix-1)
        jr chret

; --- errors ---

synerr: ld a,X_SYNTAX
        jr raise
fcerr:  ld a,X_FC
        jr raise
tmerr:  ld a,X_TYPE
        jr raise
nameerr:
        ld a,X_NAME
; The error A. A statement's own handles are closed.
raise:  push af
        call closeown
        pop af
        ld e,a
        ld ix,B_ERROR
        ld iy,(EXPTBL - 1)
        jp CALSLT

; A program has ended itself (00h, 62h), or its own disk call met a disk error: A = the code, B = the disk's behind "aborted".
; BASIC gives its error, or goes to its prompt.
h_abort:
        ei
        cp E_ABORT
        jr nz,ab_1
        ld a,b
ab_1:   or a
        jr z,ab_ready
        cp E_CTRLC
        jr z,ab_ready
        cp E_STOP
        jr z,ab_ready
        ld hl,ab_own
        ld c,(hl)
ab_2:   inc hl
        cp (hl)
        jr z,raise              ; no error of BASIC's: "Unprintable error"
        dec c
        jr nz,ab_2
        call basicerr
        jr raise
ab_own: db 5, E_HDEAD,E_IHAND,E_NOPEN,E_NHAND,E_ACCV    ; only statements have an error for these
ab_ready:
        ld ix,READYR
        ld iy,(EXPTBL - 1)
        jp CALSLT

; A call of the kernel from here: after a disk error it comes back, where a program's own ends the program. Registers as the call's.
bsys:   push af
        push hl
        push de
        ld a,0C9h
        call absw
        pop de
        pop hl
        pop af
        call SYSTEM
        push af
        push hl
        push de
        ld a,0F7h
        call absw
        pop de
        pop hl
        pop af
        ret

; Closes the handles in CV_H1 and CV_H2. Changes all.
closeown:
        ld iy,(SECBUF)
        ld b,(iy-NV_H1)
        ld (iy-NV_H1),0FFh
        call co_1
        ld b,(iy-NV_H2)
        ld (iy-NV_H2),0FFh
co_1:   inc b
        ret z
        dec b
        ld c,45h
        jp bsys

; A call of the kernel that must succeed; dosq gives the error in A, NZ, and after a disk error the disk's.
dos:    call dosq
        ret z
; An error first writes out what waits for any drive, and an error from that takes its place, as on 2.20 (evidence/dos2k_errflush.out).
dos_e:  push af
        call flushq
        pop bc
        jr nz,de_1
        ld a,b
de_1:   call basicerr
        jp raise
flushq: ld bc,0FF5Fh            ; FLUSH, every drive
        ld d,c
dosq:   call bsys
        or a
        ret z
        cp E_ABORT
        jr nz,dq_1
        ld a,b
dq_1:   or a
        ret

; A = BASIC's error for the kernel's error A; one without a place here keeps its number. Keeps the others.
basicerr:
        push hl
        push bc
        ld c,a
        ld hl,errtab
be_1:   ld a,(hl)
        inc hl
        or a
        jr z,be_2
        cp c
        ld a,(hl)
        inc hl
        jr nz,be_1
        ld c,a
be_2:   ld a,c
        pop bc
        pop hl
        ret
errtab: db E_NOFIL,53, E_FOPEN,64, E_EOF,55, E_IFNM,56, E_IPATH,56, E_PLONG,56, E_IDRV,62, E_DUPF,65, E_FILEX,65, E_DIRNE,65, E_DKFUL,66, E_DRFUL,67
        db E_WPROT,68, E_NCOMP,69, E_WRERR,69, E_DISK,69, E_DATA,69, E_RNF,69, E_UFORM,69, E_SEEK,69, E_NDOS,69, E_BADFAT,60, E_NRDY,70, E_WDISK,69, E_WFILE,69, E_VERFY,69
        db E_FILRO,72, E_DIRX,73, E_NODIR,74, E_RAMDX,75, E_NHAND,67, E_NOPEN,59, E_IHAND,59, E_HDEAD,59, E_DOT,56, E_ACCV,61, 0BBh,62, 0C8h,60, 0CDh,65, 0

; --- BASIC's routines ---

; IX in the main ROM's slot; the other registers as it wants them and gives them. Interrupts are on afterwards.
calb:   ld iy,(EXPTBL - 1)
        call CALSLT
        ei
        ret
chrgtr: ld ix,B_CHRGTR
        jr calb
frmevl: ld ix,B_FRMEVL
        jr calb
frmqnt: ld ix,B_FRMQNT
        jr calb
getbyt: ld ix,B_GETBYT
        jr calb
frestr: ld ix,B_FRESTR
        jr calb
finprt: ld ix,B_FINPRT
        jr calb

; A = the character at HL that is no blank. Changes HL.
blanks: ld a,(hl)
        cp ' '
        ret nz
        inc hl
        jr blanks
; The statement must end at HL.
endstmt:
        call isend
        ret z
        jp synerr
; Z: the statement ends at HL, behind the blanks. Changes A, HL.
isend:  call blanks
        or a
        ret z
        cp ':'
        ret
; The next character must be A, and HL goes behind it.
expect: push bc
        ld b,a
        call blanks
        cp b
        pop bc
        jp nz,synerr
        inc hl
        ret
; DE = the variable whose name is at HL, A = its type, Z: a string.
getvar: call blanks
        ld ix,B_PTRGET
        call calb
        ld a,(VALTYP)
        cp 3
        ret

; A string expression at HL. Out: HL behind it, DE = the string, A = its length, Z: 0.
strexp: call frmevl
        ld a,(VALTYP)
        cp 3
        jp nz,tmerr
        push hl
        call frestr
        ld a,(hl)
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)
        pop hl
        or a
        ret
; A file name at HL, by BASIC's own routine, which calls H.PARD: h_pard puts it in (SECBUF). Out: HL behind it. A device's name is an error.
nameexp:
        ld ix,B_FILEVL
        call calb
        ld a,d
        cp 9
        ret c
        ld a,X_DRIVE
        jp raise
; DE = a name, A = its length, Z: 0. To (SECBUF), with a 0 behind it. It is read as the 8 and 3 places of a directory entry: blanks behind a short name,
; or a point, end the name; blanks at the end go. Behind a full extension the kernels differ, see sn_9 (evidence/dos2names_probe.out). What
; does not read so is an error, but with a directory in it, or as . and .., it goes to the kernel as it is, without blanks. Keeps HL.
setname:
        push hl
        jp z,nameerr
        cp 64
        jp nc,nameerr
        ld c,a
        ld b,0
        push bc
        push de
        ld h,d
        ld l,e
        xor a
        cpir                    ; a 0 in it?
        pop hl
        pop bc
        jp z,nameerr
        push bc
        push hl
        ld de,(SECBUF)
        ld b,c                  ; B = the characters left
        ld c,8
        ld a,b
        dec a
        jr z,sn_1
        inc hl
        ld a,(hl)
        dec hl
        cp ':'
        jr nz,sn_1
        dec b
        ld a,(hl)
        call sn_put
        ld a,(hl)
        call sn_put
        inc b                   ; the letter and the colon are two of them, and do not count for the 8
        ld c,8
        ld a,b
        or a
        jp z,sn_ok              ; a drive alone
sn_1:   ld a,b                  ; the name
        or a
        jp z,sn_ok
        ld a,(hl)
        cp '.'
        jr z,sn_4
        cp ' '
        jr z,sn_2
        call sn_chr
        jr nz,sn_1
sn_8th: ld a,b                  ; the 8 places are full
        or a
        jr z,sn_ok
        ld a,(hl)
        cp '.'
        jr z,sn_5
        jr sn_6
sn_2:   ld a,c                  ; the blanks behind it: they are places too
        cp 8
        jr z,sn_raw
sn_3:   inc hl
        dec b
        jr z,sn_ok
        dec c
        jr z,sn_8th
        ld a,(hl)
        cp ' '
        jr z,sn_3
        cp '.'
        jr nz,sn_6
sn_4:   ld a,c
        cp 8
        jr z,sn_raw             ; no name before it
sn_5:   inc hl
        dec b
sn_6:   ld a,'.'
        ld (de),a
        inc de
        ld c,3
sn_7:   ld a,b                  ; the extension
        or a
        jr z,sn_ok
        ld a,(hl)
        cp ' '
        jr z,sn_8
        cp '.'
        jr z,sn_raw
        call sn_chr
        jr nz,sn_7
        jr sn_9
sn_8:   inc hl                  ; behind a blank only blanks
        dec b
        jr z,sn_ok
        dec c
        jr z,sn_10
        ld a,(hl)
        cp ' '
        jr z,sn_8
        jr sn_raw
sn_9:   ld a,b                  ; behind a full extension
        or a
        jr z,sn_ok
        ld a,(hl)
        cp ' '
        jr z,sn_11
        ld a,(MSXVER)
        cp 3
        jr z,sn_raw             ; more letters: the turbo R's kernel refuses them, kernel 2.20 cuts them off
        ld a,(hl)
        call sn_chr
        jr sn_9
sn_10:  ld a,b                  ; behind one with blanks in it
        or a
        jr z,sn_ok
        ld a,(hl)
        cp ' '
        jr nz,sn_raw
sn_11:  ld a,(MSXVER)
        cp 3
        jr z,sn_ok              ; a blank: on the turbo R it ends it all, on 2.20 only blanks may follow
sn_12:  inc hl
        dec b
        jr z,sn_ok
        ld a,(hl)
        cp ' '
        jr z,sn_12
        jr sn_raw
sn_ok:  pop hl
        pop hl
        jr sn_end
sn_raw: pop de                  ; not 8 and 3
        pop bc
        ld h,d
        ld l,e
        ld a,c
        cp 3
        jr c,sn_r1
        inc hl
        ld a,(hl)
        inc hl
        cp ':'
        jr z,sn_r1
        ld h,d
        ld l,e
sn_r1:  ld a,(hl)
        cp '.'
        ld h,d
        ld l,e
        push bc
        ld a,'\'
        jr z,sn_r2
sn_r3:  ld a,(hl)               ; a \ that is no half of a kanji
        call sn_lead
        jr nc,sn_r4
        inc hl
        dec bc
        ld a,b
        or c
        jr z,sn_r5
        ld a,(hl)
        jr sn_r6
sn_r4:  cp '\'
        jr z,sn_r2
sn_r6:  inc hl
        dec bc
        ld a,b
        or c
        jr nz,sn_r3
sn_r5:  dec a                   ; NZ: none
sn_r2:  pop bc
        jp nz,nameerr
        ld h,d
        ld l,e
        push bc
        ld a,' '
        cpir
        pop bc
        jp z,nameerr
        ex de,hl
        ld de,(SECBUF)
        ldir
; The kernel's "parse pathname" looks at it before any drive is touched: what it leaves over is no name.
sn_end: xor a
        ld (de),a
        push bc
        ld de,(SECBUF)
        ld bc,5Bh
        call dos
        ld a,(de)
        or a
        jp nz,nameerr
        ld a,b                  ; bit 0 something, 1 a directory, 3 a main name
        and 0Bh
        dec a
        jr nz,sn_good
        ld a,c                  ; .DAT alone; a drive that is not there comes first
        call needdrive
        jp nameerr
sn_good:
        pop bc
        pop hl
        xor a
        ret
; A = a character of the name: to DE. Z: the last place. It does not come back for a \ or a colon.
; Of a kanji both bytes go, whatever the second one is. In the last place there is none: its first byte is left out, and the second one counts by itself.
sn_chr: call sn_lead
        jr nc,sn_one
        ld a,c
        dec a
        jr z,sn_skip
        ld a,b
        dec a
        ld a,(hl)
        jr z,sn_put             ; nothing behind it
        call sn_put
        ld a,(hl)
        jr sn_put
sn_skip:
        inc hl
        dec b
        dec c
        ret
sn_one: cp '\'
        jr z,sn_no
        cp ':'
        jr z,sn_no
sn_put: ld (de),a
        inc de
        inc hl
        dec b
        dec c
        ret
sn_no:  pop af
        jp sn_raw
; Carry: A is the first byte of a kanji, on a Japanese machine. Keeps the registers.
sn_lead:
        push bc
        ld b,a
        ld a,(BASRVN)
        and 0Fh
        jr nz,sn_l1             ; NC
        ld a,b
        xor 20h                 ; 80h-9Fh and E0h-FCh
        sub 0A0h
        cp 3Dh
sn_l1:  ld a,b
        pop bc
        ret
sn_bad: jp nameerr

; ( a file name ) and the statement's end, for the CALL statements.
nameparen:
        ld a,'('
        call expect
        call nameexp
closeparen:
        ld a,')'
        call expect
        jp endstmt

; A = a drive, 0 the current one, 1 A:. Raises an error when the machine does not have it. Keeps all but AF, C.
needdrive:
        push hl
        push de
        push bc
        ld b,a
        or a
        jr z,nd_ok
        cp 9
        jr nc,nd_no
        push bc
        ld c,18h
        call bsys
        pop bc
        ld a,l
nd_1:   rrca
        djnz nd_1
        jr nc,nd_no
nd_ok:  pop bc
        pop de
        pop hl
        ret
nd_no:  ld a,X_DRIVE
        jp raise

; --- numbers ---

; The magnitude of the number in DAC, without what is behind the point. Out: DE:HL, and carry when it has more than 9 digits; B = its sign, bit 7.
; Changes all but IY.
magnitude:
        ld a,(VALTYP)
        cp 3
        jp z,tmerr
        jr nc,mg_flt
        ld hl,(DAC + 2)
        ld de,0
        ld b,h
        or a
        bit 7,h
        ret z
        xor a
        sub l
        ld l,a
        sbc a,a
        sub h
        ld h,a
        or a
        ret
mg_flt: cp 4
        jr nz,mg_1
        ld hl,0                 ; a single number's last digits
        ld (DAC + 4),hl
        ld (DAC + 6),hl
mg_1:   ld hl,0
        ld d,h
        ld e,l
        ld a,(DAC)
        ld b,a
        and 7Fh
        sub 41h                 ; its digits before the point, less one
        ccf
        ret nc
        cp 9
        ccf
        ret c
        ld c,b
        inc a
        ld b,a
        ld ix,DAC + 1
        ld a,1
mg_2:   push bc
        push af                 ; odd: the high digit is next
        push de
        push hl
        call twice
        call twice
        pop bc
        add hl,bc
        ex de,hl
        pop bc
        adc hl,bc
        ex de,hl
        call twice
        pop af
        xor 1
        push af
        ld a,(ix+0)
        jr nz,mg_3
        rrca
        rrca
        rrca
        rrca
        jr mg_4
mg_3:   inc ix
mg_4:   and 15
        ld c,a
        ld b,0
        add hl,bc
        jr nc,mg_5
        inc de
mg_5:   pop af
        pop bc
        djnz mg_2
        ld b,c
        or a
        ret
; The record number in DAC: DE:HL. A fraction goes, but the lower 16 bits are rounded as BASIC rounds an address: 40000.1 is 40001 and 65535.1 is 0
; (evidence: probes/basic/answers/record_fraction.bas, record_round.bas). Changes ARG.
recnum: call magnitude
        jp c,overflow
        bit 7,b
        jp nz,fcerr
        ld a,(VALTYP)
        cp 2
        ret z
        push de                 ; [the higher 16 bits]
        ld hl,-8
        add hl,sp
        ld sp,hl
        ex de,hl
        ld hl,DAC
        ld bc,8
        ldir                    ; [the number]
        ld hl,8
        add hl,sp
        ld e,(hl)
        inc hl
        ld d,(hl)
        ld hl,0
        call todouble
        ld hl,DAC
        ld de,ARG
        ld bc,8
        ldir
        ld hl,0
        add hl,sp
        ld de,DAC
        ld c,8
        ldir
        ld sp,hl
        call 268Ch              ; DAC less ARG
        ld ix,B_DACADR
        call calb
        pop hl
        ex de,hl
        ret
twice:  add hl,hl
        rl e
        rl d
        ret

; DAC = DE:HL, a double number.
todouble:
        push hl
        ex de,hl
        call td_1
        ld bc,6545h             ; times the single number 65536
        ld de,6053h
        call 325Ch
        ld hl,DAC
        ld de,ARG
        ld bc,8
        ldir
        pop hl
        call td_1
        call 3042h
        call 269Ah              ; and the sum
        ld a,8
        ld (VALTYP),a
        ret
td_1:   ld ix,46FFh             ; the single number HL
        jp calb
; DAC = the integer HL.
toint:  ld (DAC + 2),hl
        ld a,2
        ld (VALTYP),a
        ret

        include "basstart.asm"
        include "basstmt.asm"
        include "bascopy.asm"
        include "basbin.asm"
        include "baschan.asm"
        include "basfield.asm"
        include "baserr.asm"
        end
