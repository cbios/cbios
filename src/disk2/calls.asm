; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; calls.asm -- the kernel's start, and which routine does which function.
;
; A routine gets the caller's A, BC, DE and HL (r_ix: IX) and leaves its results there, with the error in A from function 40h on.

; B = the number of segments of the primary mapper, C = how many of the last ones are taken already. Interrupts are off.
kinit:  push bc
        ld hl,DATA
        ld de,DATA + 1
        ld bc,3FFFh
        ld (hl),0
        ldir
        ld hl,(SSECBUF)
        ld (dtaptr),hl
        pop bc
        ld hl,segstat           ; the basic 64 KB is the system's, and so are the two highest and those above them
        ld a,SEG_SYS
        ld (hl),a
        inc l
        ld (hl),a
        inc l
        ld (hl),a
        inc l
        ld (hl),a
        ld l,b
        ld b,c
        inc b
        inc b
ki_top: dec l
        ld (hl),a
        djnz ki_top
        xor a
        ld (rd_set),a
        IF KERNEL = 0231h
        dec a                   ; it starts with VERIFY on (evidence/dos2k_calls_231.out)
        ENDIF
        ld (VERIFY),a
        call segtab          ; what the states leave of the segment is for the environment, processes and sector buffers
ki_map: ld c,(ix+1)
        call nextmap
        ld a,(ix+0)
        or a
        jr nz,ki_map
        dec h                   ; the last mapper's page of states is used as far as it has segments
        ld l,c
        ld (bufs),hl
        ld bc,MAXBUF * 8
        add hl,bc
        ld (envbeg),hl
        ld hl,records + R_NUM
        ld de,RECSIZE
        ld bc,RECORDS * 256 + 1
ki_num: ld (hl),c
        inc c
        add hl,de
        djnz ki_num
        ld a,5                  ; the ROM has them
        call romcall
        ld hl,BOUNCE + 16
        ld de,TABLES
        ld bc,TABLEN
        ldir
        call stdopen            ; handles 0 to 4
        jp drvinit

kbdos:  ld a,(r_bc)
        ld (fn),a
        cp FNCOUNT
        jp nc,k_none
        ld l,a
        ld h,0
        add hl,hl
        ld de,fntab
        add hl,de
        ld a,(hl)
        inc hl
        ld h,(hl)
        ld l,a
        or h
        jp z,k_none
        ld de,k_done
        push de
        push hl
        ld hl,callno            ; a drive's disk is looked at once per call
        inc (hl)
        jr nz,nr_2
        inc (hl)
        ld hl,drvtab + D_CALL
        ld de,32
        ld b,MAXDRV
nr_1:   ld (hl),d
        add hl,de
        djnz nr_1
nr_2:
        xor a
        ld (mt_path),a          ; an aborted call can have left them
        ld (io_sys),a
        ld bc,(r_bc)
        ld de,(r_de)
        ld hl,(r_hl)
        ld a,(r_a)
        ret
k_done: ld (r_bc),bc
        ld (r_de),de
        ld (r_hl),hl
        ld (r_a),a
        ld b,a
        ld a,(fn)
        cp 65h
        ret z                   ; it has just cleared the last error
        cp 40h
        ld a,b
        jr nc,k_err
        ld a,(fn)
        ld hl,noresult
        ld c,NORES
k_nr:   cp (hl)
        inc hl
        jr z,k_hl0
        dec c
        jr nz,k_nr
        jr k_cpm
k_hl0:  ld hl,0                 ; as 2.20. MSXDOS2.SYS gives H to a program as B
        ld (r_hl),hl
k_cpm:  ld a,(r_a)
        push af
        call k_via
        pop bc
        ld a,(r_via)
        or a
        ld hl,r_a
        ld a,(hl)
        jr nz,k_err
        ld (hl),b               ; the functions from CP/M give no error at $F37D, but function 65h does afterwards
k_err:  ld (lasterr),a
        ret
; Function (fn), one from CP/M: r_a = the error, B = what A is at $F37D. See evidence/dos2k_f37a_220.out.
k_via:  ld a,(fn)
        cp 2Fh                  ; sectors, a drive's parameters: it is that already
        ret nc
        ld hl,r_a
        sub 0Fh                 ; those with a file control block have it in C
        cp 9
        jr c,kv_fcb
        sub 21h - 0Fh
        cp 8
        jr c,kv_fcb
        ld a,(fn)
        ld (hl),0
        cp 1Bh                  ; the sectors of a cluster
        jr z,kv_1
        cp 0Eh                  ; no such drive
        jr z,kv_4
        cp 2Ah                  ; the day of the week
        jr z,kv_2
        ld c,E_IDATE
        cp 2Bh
        jr z,kv_3
        ld c,E_ITIME
        cp 2Dh
        ret nz
kv_3:   ld a,b                  ; 0 or FFh
        ld (r_bc),a
        or a
        ret z
        ld (hl),c
        ret
kv_4:   ld a,(r_de)
        inc a
        call drvlog
        ret nc
        ld (hl),E_IDRV
        ret
kv_fcb: ld a,(r_bc)
        ld (hl),a
        ret
kv_1:   ld (hl),E_IDRV
        inc b
        ret z
        dec b
        ld (hl),0
kv_2:   ld a,(r_via)            ; a program expects the sectors of a cluster in BC
        or a
        ret z
        ld a,b
        ld (r_bc),a
        ret
k_none: ld a,E_IBDOS
        ld (r_a),a
        jr k_err

f_cpmver:                       ; 0Ch
        ld hl,0022h
        ld a,l
        ld b,h
        ret
f_login:                        ; 18h: a bit per drive
        ld hl,0
        ld b,MAXDRV
lg_1:   ld a,b
        call drvlog
        ccf
        adc hl,hl
        djnz lg_1
        ld a,l
        ret
f_seldsk:                       ; 0Eh: E = the drive, 0 = A:. Out: L = the number of drives
        ld hl,(DRIVES)
        ld h,0
        ld a,e
        inc a
        call drvlog
        jr c,sd_no
        ld a,e
        inc a
        ld (curdrv),a
sd_no:  ld a,l
        ret
f_curdrv:                       ; 19h
        ld a,(curdrv)
        dec a
        ld b,0
        ld h,b
        ld l,a
        ret
f_setdta:                       ; 1Ah
        ld (dtaptr),de
        ret
f_verify:                       ; 2Eh
        ld a,e
        cp 1
        sbc a,a
        cpl                     ; 0, or FFh
        ld (VERIFY),a
        xor a
        ret
f_getdta:                       ; 57h
        ld de,(dtaptr)
        xor a
        ret
f_getvfy:                       ; 58h
        ld a,(VERIFY)
        ld b,a
        xor a
        ret
f_error:                        ; 65h
        ld hl,lasterr
        ld b,(hl)
        xor a
        ld (hl),a
        ret
f_dosver:                       ; 6Fh: the kernel's version, and MSXDOS2.SYS's, which is not there
        ld bc,KERNEL
        ld de,0
        xor a
        ret

fntab:  dw f_term0,f_conin,f_conout,f_auxin,f_auxout,f_lstout,f_dirio,f_dirin                 ; 00
        dw f_innoe,f_strout,f_bufin,f_const,f_cpmver,f_dskrst,f_seldsk,f_fopen
        dw f_fclose,f_sfirst,f_snext,f_fdel,f_rdseq,f_wrseq,f_fmake,f_fren                    ; 10
        dw f_login,f_curdrv,f_setdta,f_alloc,0,0,0,0
        dw 0,f_rdrnd,f_wrrnd,f_fsize,f_setrnd,0,f_wrblk,f_rdblk                               ; 20
        dw f_wrzer,0,f_gdate,f_sdate,f_gtime,f_stime,f_verify,f_rdabs
        dw f_wrabs,f_dparm,0,0,0,0,0,0                                                  ; 30
        dw 0,0,0,0,0,0,0,0
        dw f_ffirst,f_fnext,f_fnew,f_open,f_create,f_close,f_ensure,f_dup               ; 40
        dw f_read,f_write,f_seek,f_ioctl,f_htest,f_delete,f_rename,f_move
        dw f_attr,f_ftime,f_hdelete,f_hrename,f_hmove,f_hattr,f_hftime,f_getdta         ; 50
        dw f_getvfy,f_getcd,f_chdir,f_parse,f_pfile,f_chkchr,f_wpath,f_flush
        dw f_fork,f_join,f_term,0,0,f_error,f_explain,f_format                          ; 60
        dw f_ramd,f_buffer,f_assign,f_genv,f_senv,f_fenv,f_dskchk,f_dosver
        dw f_redir                                                                      ; 70
FNCOUNT equ ($ - fntab) / 2
