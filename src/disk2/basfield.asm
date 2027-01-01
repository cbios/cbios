; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; basfield.asm -- FIELD, LSET, RSET, and MKI$ to CVD. Part of bank 2.

; FIELD [#]n, width AS variable, ... HL and A come from BASIC and go to its own GETBYT: it may have read a number already.
h_fiel: ei
        cp '#'
        jr nz,fd_1
        inc hl
fd_1:   call getbyt
        jp z,synerr
        ld d,a
        ld a,(MAXFIL)
        cp d
        ld a,X_FNUM
        jp c,raise
        push hl
        ld a,d
        call block
        pop hl
        ld a,(ix+0)
        or a
        ld a,X_NOTOPEN
        jp z,raise
        ld a,(ix+4)
        cp 9
        jp nc,fcerr
        ld a,(ix+0)
        cp 4
        jp nz,moderr
        push ix
        pop de
        ld a,(ix+2)             ; the record's end, less one
        ex de,hl
        ld bc,BK_BUF
        add hl,bc
        push hl                 ; [the next field's place]
        ld c,a
        add hl,bc
        inc hl
        ex de,hl
        push de                 ; [the end]
fd_lp:  call blanks
        cp ','
        jr z,fd_field
        pop de
        pop de
        jp stmtret
fd_field:
        inc hl
        call getbyt
        push de                 ; [E = the width]
        call isas
        jp nz,synerr
        call getvar
        jp nz,tmerr
        pop bc
        pop ix                  ; the end
        ex (sp),hl              ; HL = the place; [the text]
        push hl
        ld b,0
        add hl,bc
        ex (sp),hl              ; [the next place]
        push de                 ; [the variable]
        ex de,hl                ; DE = the place
        push ix
        pop hl
        or a
        sbc hl,de
        sbc hl,bc
        ld a,X_FIELD
        jp c,raise              ; before the variable changes
        pop hl
        ld (hl),c
        inc hl
        ld (hl),e
        inc hl
        ld (hl),d
        pop de
        pop hl
        push de
        push ix
        jr fd_lp

h_lset: xor a
        jr ls_0
h_rset: ld a,1
ls_0:   ei
        push af                 ; [1: to the right]
        call getvar
        jp nz,tmerr
        push de                 ; [the variable]
        ld a,0EFh               ; =
        call expect
        call frmevl
        ld a,(VALTYP)
        cp 3
        jp nz,tmerr
        ex (sp),hl              ; HL = the variable; [BASIC's text]
        push hl
        call ownstr             ; while the text is still a value BASIC looks after: this can move the strings
        call frestr
        ld c,(hl)
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)               ; DE, C: the text
        pop hl
        ld b,(hl)
        inc hl
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        ld a,c
        cp b
        jr c,ls_1
        ld c,b
ls_1:   ld a,b
        sub c
        ld b,a                  ; B = the blanks
        pop ix
        pop af
        push ix
        or a
        call nz,ls_bl
        inc c
        jr ls_3
ls_2:   ld a,(de)
        ld (hl),a
        inc de
        inc hl
ls_3:   dec c
        jr nz,ls_2
        call ls_bl
        pop hl
        jp stmtret
; HL = a string variable. When its text lies in the program, below VARTAB, it gets a copy in the string space, so that LSET and RSET do not write into the
; program (evidence/lsetown_probe.out). Out of string space is BASIC's error.
ownstr: ld a,(hl)
        or a
        ret z
        push hl
        inc hl
        ld e,(hl)
        inc hl
        ld d,(hl)
        ld hl,(VARTAB)
        scf
        sbc hl,de
        pop hl
        ret c
        push hl
        push de
        ld ix,B_STRINI
        call calb               ; DE = A bytes of the string space, described in DSCTMP
        pop bc
        pop hl
        inc hl
        ld (hl),e
        inc hl
        ld (hl),d
        ld h,b
        ld l,c
        ld bc,(DSCTMP)
        ld b,0
        ldir
        ret
ls_bl:  inc b
ls_4:   dec b
        ret z
        ld (hl),' '
        inc hl
        jr ls_4

; MKI$, MKS$, MKD$: the argument is in DAC. Single and double numbers differ in their last bytes alone.
h_mki:  ei
        ld a,(VALTYP)
        cp 2
        jr z,mk_i
        call magnitude
        jp c,overflow
        ld a,d
        or e
        jp nz,overflow
        bit 7,b
        jr nz,mk_neg
        bit 7,h
        jp nz,overflow
        jr mk_s
mk_neg: xor a
        sub l
        ld l,a
        sbc a,a
        sub h
        ld h,a
        bit 7,h
        jr nz,mk_s
        or l
        jp nz,overflow
mk_s:   ld (DAC + 2),hl
mk_i:   ld c,2
        jr mkstr
h_mks:  ei
        call tosingle
        ld c,4
        jr mkstr
h_mkd:  ei
        ld a,(VALTYP)
        ld c,a
        cp 8
        jr z,mkstr
        call tosingle
        ld hl,0
        ld (DAC + 4),hl
        ld (DAC + 6),hl
        ld c,8
mkstr:  ld a,c
        ld (VALTYP),a
        ld ix,B_STRINI
        call calb               ; DE = that many bytes of the string space, described in DSCTMP
        ex de,hl
        call 2F10h              ; DAC goes there
        ld a,3
        ld (VALTYP),a
        ld de,DSCTMP
        ld hl,(TEMPPT)
        ld (DAC + 2),hl
        call 2EF3h              ; and the description to a place of its own
        ld (TEMPPT),hl
        jp fnend

; The number in DAC becomes a single one, rounded on its seventh digit. BASIC's own routine for this needs BASIC in page 1.
tosingle:
        ld a,(VALTYP)
        cp 3
        jp z,tmerr
        jr nc,ts_1
        ld hl,(DAC + 2)
        bit 7,h
        jp z,td_1               ; which takes a word without a sign
        ex de,hl
        ld hl,0
        or a
        sbc hl,de
        call td_1
        ld hl,DAC
        set 7,(hl)
        ret
ts_1:   cp 4
        ret z
        ld a,(DAC + 4)
        cp 50h
        ret c
        ld hl,DAC + 3
        ld b,3
ts_2:   ld a,(hl)
        add a,1
        daa
        ld (hl),a
        ret nc
        dec hl
        djnz ts_2
        inc hl
        ld (hl),10h             ; 999999.5
        dec hl
        inc (hl)
        ld a,(hl)
        and 7Fh
        ret nz
        jp overflow

h_cvi:  ld c,2
        jr cvx
h_cvs:  ld c,4
        jr cvx
h_cvd:  ld c,8
cvx:    ei
        push bc
        call frestr
        pop bc
        ld a,(hl)
        cp c
        jp c,fcerr
        inc hl
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        ld a,c
        ld (VALTYP),a
        call 2F08h              ; as many bytes as the type has, to DAC
        jp fnend
