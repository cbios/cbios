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
B_NEWSTT  equ 4601h             ; the next statement, from HL
B_CHRGTR  equ 4666h
B_FRMEVL  equ 4C64h
B_GETBYT  equ 521Ch
B_FILEVL  equ 6A0Eh             ; a file name's device: A = up to 8 for a drive; it raises the error for one it does not know
B_FRMQNT  equ 542Fh             ; an address, -32768 to 65535
B_PTRGET  equ 5EA4h
B_STRINI  equ 6627h
B_FRESTR  equ 67D0h
B_LINKER  equ 4253h             ; the lines' links from DE on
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
RDPRIM  equ 0F380h
LPTPOS  equ 0F415h
CURLIN  equ 0F41Ch
BUF     equ 0F55Eh
VALTYP  equ 0F663h
TEMPPT  equ 0F678h
DSCTMP  equ 0F698h
STREND  equ 0F6C6h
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

; --- the ways back to BASIC ---

; A statement is done: HL = the text behind it.
stmtend:
        ld sp,(SAVSTK)
        ld de,B_NEWSTT
        push de
        ei
; BASIC's ROM in page 1, by RDPRIM of page 3, whose RET goes to what is on the stack. Keeps HL.
tobasic:
        in a,(PSL)
        and 0F3h
        ld d,a
        jp RDPRIM

; A function's value is in DAC. The inter-slot call's frame and BASIC's own return word go. DE = BASIC's HL.
fnend:  call frame
        add a,2
        ld l,a
        ld h,0
        add hl,sp
        ld sp,hl
        ex de,hl
        jr tobasic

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
        jp SYSTEM

; A call of the kernel that must succeed; dosq gives the error in A, NZ, and after a disk error the disk's.
dos:    call dosq
        ret z
        call basicerr
        jr raise
dosq:   call SYSTEM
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
        db E_WPROT,68, E_NCOMP,69, E_WRERR,69, E_DISK,69, E_DATA,69, E_RNF,69, E_UFORM,69, E_SEEK,69, E_NDOS,60, E_BADFAT,60, E_NRDY,70, E_WDISK,70, E_WFILE,70
        db E_FILRO,72, E_DIRX,73, E_NODIR,74, E_RAMDX,75, E_NHAND,67, E_NOPEN,59, E_IHAND,59, E_HDEAD,59, E_NORAM,7, E_DOT,56, E_IATTR,56, E_ACCV,61, 0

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

; A = the character at HL that is no blank. Changes HL.
blanks: ld a,(hl)
        cp ' '
        ret nz
        inc hl
        jr blanks
; The statement must end at HL.
endstmt:
        call blanks
        or a
        ret z
        cp ':'
        ret z
        jp synerr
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
; The same for a file name, which goes to (SECBUF). An empty one is an error.
nameexp:
        call strexp
        call devname
; DE = a name, A = its length: to (SECBUF), with a 0 behind it; by putname: to IY. Blanks at its end go; without a directory, blanks in it are a point, as if the
; name lay in the 8 and 3 places of a directory entry. The kernel refuses what is still wrong then. Keeps HL.
setname:
        push hl
        ex de,hl
        ld de,(SECBUF)
        ld c,a
        ld b,0
        jr z,sn_bad
        cp 64
        jr nc,sn_bad
        push de
        ldir
        xor a
        ld (de),a
        pop hl
        push de
        pop bc                  ; BC = its end
        push hl
sn_1:   dec bc
        ld a,(bc)
        cp ' '
        jr nz,sn_2
        xor a
        ld (bc),a
        or a
        sbc hl,bc
        add hl,bc
        jr nz,sn_1
sn_2:   pop hl
        push hl
        inc bc                  ; a 0 in it?
        sbc hl,bc
        ex de,hl
        pop hl
        push hl
sn_3:   ld a,(hl)
        or a
        jr z,sn_4
        cp '\'
        jr z,sn_x
        inc hl
        jr sn_3
sn_4:   sbc hl,bc
        jr nz,sn_bad
        pop hl
        push hl
sn_5:   ld a,(hl)               ; the first blanks
        inc hl
        or a
        jr z,sn_9
        cp ' '
        jr nz,sn_5
        dec hl
        ld (hl),'.'
        inc hl
        ld d,h
        ld e,l
        call blanks
sn_6:   ld a,(hl)
        ld (de),a
        inc hl
        inc de
        or a
        jr nz,sn_6
sn_x:   pop hl
        pop hl
        ret
sn_9:   pop hl                  ; no blanks, no directory: what is longer than 8 goes on behind the point
        push hl
        inc hl
        ld a,(hl)
        dec hl
        cp ':'
        jr nz,sn_10
        inc hl
        inc hl
sn_10:  ld b,8
sn_11:  ld a,(hl)
        or a
        jr z,sn_x
        cp '.'
        jr z,sn_x
        inc hl
        djnz sn_11
        ld a,(hl)
        or a
        jr z,sn_x
        ld c,'.'
        cp c
        jr z,sn_x
sn_12:  ld a,(hl)
        ld (hl),c
        inc hl
        ld c,a
        or a
        jr nz,sn_12
        ld (hl),a
        jr sn_x
sn_bad: jp nameerr

; What is before a colon must be one letter, and there is no second colon. Otherwise the name of a device BASIC knows is "Bad drive name", and all else
; "Bad file name", whatever is in the drive (evidence/diskdevname_probe.out). DE = the name, A = its length. Keeps A, DE, HL and Z.
devname:
        or a
        ret z
        push hl
        push af
        push de
        ld b,a
        ld c,1
dn_1:   ld a,(de)
        cp ':'
        jr z,dn_2
        inc de
        dec c
        djnz dn_1
        jr dn_ok
dn_2:   ld a,c
        or a
        jr nz,dn_dev
        dec de
        ld a,(de)
        inc de
        and 0DFh
        sub 'A'
        cp 26
        jr nc,sn_bad
dn_3:   dec b
        jr z,dn_ok
        inc de
        ld a,(de)
        cp ':'
        jr nz,dn_3
        jr sn_bad
dn_ok:  pop de
        pop af
        pop hl
        ret
dn_dev: pop hl                  ; BASIC's own routine wants it as program text
        pop bc
        ld de,(SECBUF)
        push de
        ld a,'"'
        ld (de),a
        inc de
        ld c,b
        ld b,0
        ldir
        ld (de),a
        inc de
        xor a
        ld (de),a
        pop hl
        ld ix,B_FILEVL
        call calb
        cp 9
        jr c,sn_bad
        ld a,X_DRIVE
        jp raise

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
        call SYSTEM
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
