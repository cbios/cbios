; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; process.asm -- programs that start programs (60h, 61h), their end (00h, 62h), and the environment strings (6Bh to 6Dh).

f_term0:                        ; 00h
        ld b,0
f_term:                         ; 62h: B = the code. The routine behind BREAKVECT gets it
        ld a,b
        ld b,0
        jp r_abort

; A new process gets a table of its own with the handles that may be inherited. The parent's waits in forktab.
f_fork:                         ; 60h: out: B = the parent
        xor a
        ld (rd_set),a
        ld de,64
        call room
        ld a,E_NORAM
        ret c
        ex de,hl
        call hndsave
        ld b,HANDLES            ; what is not inheritable is closed for the child only
        ld hl,handles
fk_1:   ld e,(hl)
        inc hl
        ld d,(hl)
        ld a,d
        or e
        jr z,fk_3
        push de
        pop ix
        bit M_INHER,(ix+R_MODE)
        jr z,fk_2
        inc (ix+R_REFS)
        jr fk_3
fk_2:   ld (hl),0
        dec hl
        ld (hl),0
        inc hl
fk_3:   inc hl
        djnz fk_1
        ld hl,level
        inc (hl)
        ld b,(hl)               ; processes count from 1
        xor a
        ret
; What ends a process: its memory is free again, and jointab gets the numbers of its handles' records.
joinsave:
        call freepid
        ld de,jointab
; The record's number of every handle, 0: closed, to DE.
hndsave:
        ld hl,handles
        ld b,HANDLES
fk_0:   ld a,(hl)
        inc hl
        push hl
        ld h,(hl)
        ld l,a
        or h
        jr z,fk_00
        inc hl
        inc hl
        inc hl
        ld a,(hl)
fk_00:  pop hl
        inc hl
        ld (de),a
        inc de
        djnz fk_0
        ret
; HL = record A, or 0. Changes AF.
numrec: ld hl,0
        or a
        ret z
        push de
        ld hl,records - RECSIZE
        ld de,RECSIZE
nu_1:   add hl,de
        dec a
        jr nz,nu_1
        pop de
        ret
; HL = the end of what grows from envbeg on: the environment, and then for every process that waits 64 bytes, its table of handles.
; Keeps DE.
lowend: ld hl,(envbeg)
        ; BC = how many bytes there are from HL to the last 0, that one included
        push hl
vl_1:   ld a,(hl)
        or a
        jr z,vl_2
        call envskip
        jr vl_1
vl_2:   inc hl
        pop bc
        push bc
        or a
        sbc hl,bc
        ld b,h
        ld c,l
        pop hl
        add hl,bc
        ld a,(level)
        ld b,a                  ; 64 * the level
        ld c,0
        srl b
        rr c
        srl b
        rr c
        add hl,bc
        ret
; HL = the same. Carry: there is no room for DE bytes more below the sector buffers. Keeps DE.
room:   call lowend
        push hl
        add hl,de
        ex de,hl
        ex (sp),hl
        push hl
        ld a,(nbuf)
        add a,a
        neg
        add a,(DATA + 4000h) / 256
        ld h,a
        ld l,0
        or a
        sbc hl,de
        pop hl
        pop de
        ret

f_join:                         ; 61h: B = the process to go back to, 0: a fresh start
        xor a
        ld (rd_set),a
        ld a,b
        or a
        jr z,jo_0
        ld c,a
        ld a,(level)
        cp c
        ld a,E_IPROC
        ret c
        jr jo_1
jo_0:   ld c,1
jo_1:   ld a,b
        ld (jo_all),a
jo_lp:  ld a,(level)            ; level by level: the parent is back first, then the child's files are closed
        inc a
        cp c
        jr z,jo_end
        dec a
        jr z,jo_end
        push bc
        call joinsave
        ld hl,level
        dec (hl)
        call lowend
        ex de,hl
        ld ix,handles
        ld b,HANDLES
jo_2:   ld a,(de)
        inc de
        call numrec
        ld (ix+0),l
        ld (ix+1),h
        inc ix
        inc ix
        djnz jo_2
        call closeall
        pop bc
        jr jo_lp
jo_end: call flushall
        ld a,(jo_all)
        or a
        ld bc,0                 ; the program that called knows its child's code
        ld a,b
        ret nz
        call joinsave
        ld hl,handles
        ld de,handles + 1
        ld bc,HANDLES * 2 - 1
        ld (hl),0
        ldir
        call closeall
        call stdopen
        xor a
        ld b,a
        ld c,a
        ret

; Closes what is in jointab. An abort of one of its writes comes to closerest: the others are closed too, and their changes are lost, as
; on 2.20.
closeall:
        ld c,1
closerest:                      ; C <> 1: without writing
        ld hl,jointab
        ld b,HANDLES
cl_1x:   ld a,(hl)
        ld (hl),0
        inc hl
        or a
        jr z,cl_2
        push hl
        push bc
        call numrec
        push hl
        pop ix
        dec (ix+R_REFS)
        dec c
        jr nz,cl_3
        bit 7,(ix+R_DEV)
        jr z,cl_3
        bit F_DEAD,(ix+R_FLAG)
        call z,ensure
cl_3:
        pop bc
        pop hl
cl_2:   djnz cl_1x
        ret

; The user segments of this process, and of those it started, are free again. Changes all but C.
freepid:
        push bc
        ld a,(level)
        add a,SEG_USER
        ld e,a
        call segtab
fp_1:   ld a,(ix+0)
        or a
        jr z,fp_x
        ld l,0
        ld b,(ix+1)
fp_2:   ld a,(hl)
        cp e
        jr c,fp_3
        ld (hl),SEG_FREE
        inc (ix+2)
        dec (ix+4)
fp_3:   inc l
        djnz fp_2
        inc h
        ld bc,8
        add ix,bc
        jr fp_1
fp_x:   pop bc
        ret

; The five standard handles.
stdopen:
        ld a,1 << M_INHER
        ld (o_mode),a
        ld hl,stdtab
        ld b,5
sp_1:   push bc
        push hl
        ld a,(hl)
        call opendev
        pop hl
        pop bc
        inc hl
        djnz sp_1
        ret

; --- the environment: name, 0, value, 0 for each item, the newest one first; a 0 behind the last. In capitals: the names ---

; The caller's string at HL to DE, a page's start, at most 255 characters. Carry, and A = the error: it is longer.
; Out: C = its length.
envstr: ld b,2                  ; 128 bytes at a time
vs_1:   push bc
        push de
        ld de,BOUNCE
        ld bc,BNCLEN
        call umove
        pop de
        push hl
        ld hl,BOUNCE
        ld b,BNCLEN
vs_2:   ld a,(hl)
        ld (de),a
        or a
        jr z,vs_end
        inc hl
        inc de
        djnz vs_2
        pop hl
        pop bc
        djnz vs_1
        ld a,E_ELONG
        scf
        ret
vs_end: pop hl
        pop bc
        ld c,e
        or a
        ret
; The name from HL to envname, in capitals. Carry, and A = the error. Z: it is empty.
envkey: ld de,envname
        call envstr
        ret c
        ld hl,envname
        xor a
        ld (chst),a
vk_1:   ld a,(hl)
        or a
        jr z,vk_2
        call chk
        ld (hl),a
        inc hl
        jr nc,vk_1
        ld a,E_IENV
        ret
vk_2:   ld a,c
        or a
        ld a,0
        ret

; HL = the item envname, NZ: there is none. Changes AF, BC, DE.
envfind:
        ld hl,(envbeg)
vf_1:   ld a,(hl)
        or a
        jr z,vf_no
        push hl
        ld de,envname
vf_2:   ld a,(de)
        cp (hl)
        jr nz,vf_3
        inc de
        inc hl
        or a
        jr nz,vf_2
        pop hl
        ret
vf_3:   pop hl
        call envskip
        jr vf_1
vf_no:  inc a
        ret
envskip:                        ; HL = the item behind the one at HL
        call es_one
es_one: xor a
        ld b,a
        ld c,a
        cpir
        ret

f_genv:                         ; 6Bh: HL = the name, DE = a buffer of B bytes. Out: the value, empty when there is none
        ld a,b
        ld (e_size),a
        ld (x_ptr),de
        call envkey
        ret c
        call envfind
        jr nz,ge_no
        call es_one
        jr envgive
ge_no:  ld hl,envnone
; The string at HL to the caller's buffer.
envgive:
        xor a
        ld b,a
        ld c,a
        push hl
        cpir
        pop de
        sbc hl,de               ; its length, with the 0
        ex de,hl
        ld (linepos2),hl
        ex de,hl
        ld a,(e_size)
        ld e,a
        ld d,0
        sbc hl,de
        ld a,0
        jr z,eg_fit
        jr nc,eg_cut
        add hl,de
        ex de,hl
        ld a,0
        jr eg_fit
eg_cut: ld a,E_ELONG
eg_fit: ld (x_count),de
        push af
eg_lp:  call chunk
        jr z,eg_x
        push bc
        ld hl,(linepos2)
        ld de,BOUNCE
        ldir
        ld (linepos2),hl
        pop bc
        call give
        jr eg_lp
eg_x:   pop af
        ld de,(r_de)
        ld hl,(r_hl)
        ret
envnone:
        db 0

f_fenv:                         ; 6Dh: DE = the number, from 1; HL = a buffer of B bytes. Out: the name, empty behind the last
        ld a,b
        ld (e_size),a
        ld (x_ptr),hl
        ld hl,(envbeg)
        ld a,d
        or e
        jr z,ge_no
fe_1:   ld a,(hl)
        or a
        jr z,envgive
        dec de
        ld a,d
        or e
        jr z,envgive
        call envskip
        jr fe_1

f_senv:                         ; 6Ch: HL = the name, DE = the value; an empty value takes the item away
        push de
        call envkey
        pop hl
        ret c
        ld a,E_IENV
        ret z
        ld de,envval
        call envstr
        ret c
        ld hl,envval
        ld a,(hl)
        or a
        jr z,se_old
        call strsize
        push hl
        ld hl,envname
        call strsize
        pop de
        push hl
        add hl,de
        ex de,hl                ; DE = the new item's size
        call room               ; with the old one still there, as on 2.20
        pop bc
        ld a,E_NORAM
        ret c
        push bc
        push de
        call se_old
        call lowend
        pop de
        pop bc
        push bc
        push hl                 ; what is there goes up by DE
        add hl,de
        ex (sp),hl
        push hl
        ld de,(envbeg)
        or a
        sbc hl,de
        ld b,h
        ld c,l
        pop hl
        pop de
        dec hl
        dec de
        lddr
        pop bc
        ld hl,envname
        ld de,(envbeg)
        ldir
        ld hl,envval
se_2:   ld a,(hl)
        ld (de),a
        inc hl
        inc de
        or a
        jr nz,se_2
        ret
se_old: call envfind            ; the old item goes. A = 0, NC.
        ld a,0
        ret nz
        push hl
        call envskip
        push hl
        call lowend
        pop de                  ; behind it
        or a
        sbc hl,de
        ld b,h
        ld c,l
        ex de,hl
        pop de
        ldir
        xor a
        ret
strsize:                        ; HL = the size of the string at HL, with its 0. Changes AF, BC, DE.
        ld d,h
        ld e,l
        call es_one
        or a
        sbc hl,de
        ret
