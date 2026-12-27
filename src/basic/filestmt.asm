; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; filestmt.asm -- OPEN, CLOSE, MAXFILES, SAVE, LOAD, MERGE and RUN "file", and the one routine that opens a file of any kind.
;
; SAVE is an open, a LIST and a close. LOAD, MERGE and RUN of a text open file 0 and go to the prompt, which takes its lines from
; the file (basic/repl.asm). A program saved as numbers and tokens is the disk ROM's own (H.BINS, H.BINL).
;
; CLEAN-ROOM: own code. The hooks, their registers and their order were measured on the VG-8020 and the NMS 8250
; (evidence/fileflow_probe.py and .out).

; OPEN name [FOR INPUT|OUTPUT|APPEND] AS [#]n. The whole statement is read before anything is opened.
ex_open:
                call    file_name
                ld      a,(hl)
                ld      e,4                 ; D stays the device
                cp      FOR_TOKEN
                jr      nz,opn_as
                rst     $10
                ld      e,1
                cp      INPUT_TOKEN
                jr      z,opn_mode
                inc     e
                cp      OUT_TOKEN
                jr      z,opn_out
                ld      e,8
                ld      bc,opn_app
opn_char:
                ld      a,(bc)
                or      a
                jr      z,opn_as
                cp      (hl)
                jr      nz,opn_wrong
                inc     bc
                rst     $10                 ; blanks may stand inside every word here, as on the VG-8020
                jr      opn_char
opn_out:                                    ; OUTPUT is OUT and PUT
                rst     $10
                cp      PUT_TOKEN
                jr      nz,opn_wrong
opn_mode:
                inc     hl
opn_as:
                push    de                  ; [D = the device, E = the mode]
                dec     hl
                rst     $10
                call    upcase
                cp      'A'
                jr      nz,opn_wrong
                rst     $10
                call    upcase
                cp      'S'
opn_wrong:
                jp      nz,err_syntax
                rst     $10
                call    file_num
                jp      z,err_badfnum_raise ; file 0 is BASIC's own
                pop     bc                  ; C = the mode
                push    de
                push    bc                  ; the first word a disk ROM finds: it takes LEN= only when the device there is a drive
                call    H_NOFO
                ei
                call    stmt_must_end
                pop     de                  ; D = the device, E = the mode
                pop     bc                  ; C = the file number
                ld      a,c
                call    file_open
                jp      exp_done
opn_app:        db      "APP",END_TOKEN,0

; file_num -- [#]n at HL. Out: A = E = the number, D = 0, Z when it is 0; HL behind it.
file_num:
                cp      '#'
                jr      nz,fnu_num
                inc     hl
fnu_num:
                call    eval_byte_arg
                or      a
                ret

; CLOSE [[#]n [,[#]n ...]]
ex_close:
                jr      z,cls_all
cls_next:
                dec     hl
                rst     $10
                call    file_num
                push    hl
                jr      z,cls_done          ; CLOSE #0 does nothing
                call    fch_check_nz
                call    ms_blk
                ld      a,b
                call    nz,fch_do_close_ch
cls_done:
                pop     hl
                call    skip_comma
                jr      z,cls_next
                ret
cls_all:                                    ; every file closed, HL kept
                push    hl
                call    fch_close_all
                pop     hl
                ret

; MAXFILES = n
ex_maxfiles:
                rst     $08
                db      FILES_TOKEN
                rst     $08
                db      EQ_TOKEN
                call    eval_byte_arg
                cp      FCH_CEIL+1
                jp      nc,err_illegal
                call    stmt_must_end
                push    de
                push    hl
                call    fch_close_all
                pop     hl
                pop     de
                ld      a,e
                call    maxf_set
                jp      clr_wipe

; SAVE name [,A]. Without `,A` a disk gets the program as it is in memory; everything else gets the text.
ex_save:
                call    file_name
                call    H_SAVE
                push    de
                call    skip_comma
                jr      z,sav_text
                call    stmt_must_end
                pop     de
                ld      a,d
                cp      EXT_DRV
                jr      nc,sav_list
                call    lines_to_numbers    ; the numbers behind GOTO are numbers again, not addresses
                jp      sav_tokens
sav_text:
                ld      a,'A'
                call    opt_letter
                pop     de
sav_list:
                ld      e,2
                call    file_open0
                call    curlin_direct
                call    list_all
                xor     a
                call    fch_do_close_ch
                jp      repl

; BSAVE: the rest is at a fixed place (basic/files.asm).
                ex_bsave        equ     bsv_name

; opt_letter -- the letter in A behind a comma, and the end of the statement; anything else is a Syntax error. DE kept.
opt_letter:
                ld      b,a
                dec     hl
                rst     $10
                cp      b
                jp      nz,err_syntax
                inc     hl
                jp      stmt_must_end

; RUN name, LOAD name [,R] and MERGE name.
ex_run_file:                                ; HL = the name
                or      1
                push    af
                call    lod_name
                dec     e                   ; $FF: run it
                jr      lod_opt
ex_merge:
                xor     a                   ; Z = MERGE, NZ = LOAD and RUN
ex_load:
                or      a
                push    af                  ; a disk ROM's loader looks at this word
                call    lod_name
lod_opt:
                call    skip_comma
                jr      z,lod_run
                call    stmt_must_end
                jr      lod_open
lod_run:
                pop     af
                push    af
                jp      z,err_syntax        ; MERGE has no `,R`
                ld      a,'R'
                call    opt_letter
                ld      e,$FF
lod_open:
                push    de
                ld      e,1
                call    file_open0
                pop     de
                ld      a,e
                ld      (FILNAM),a          ; the mark the end of the file looks at
                ld      hl,(PTRFIL)
                ld      de,7
                add     hl,de
                bit     7,(hl)
                jr      z,lod_lines
                pop     af                  ; a program in tokens: the disk ROM's, which doesn't come back for LOAD and RUN
                jr      z,lod_badmode
                push    af
                call    H_BINL              ; without a disk ROM it is read like any other: a cartridge's device that sets the bit counts on it
                jr      lod_lines
lod_badmode:
                xor     a
                call    fch_do_close_ch
                jp      gp_bfm              ; Bad file mode
lod_lines:
                pop     af
                call    nz,new_prog
                call    curlin_direct
repl_file:
                jp      repl_quiet          ; the prompt reads the lines
lod_name:
                call    file_name
                jp      H_MERG

; file_close0 -- the prompt closes file 0 when it is still open, as the references do after the error's text. A file that was
; being written is closed as a random one (mode 4): what is in its record goes to the disk, no Ctrl-Z behind it. When that is an
; error too (a full disk), the second time only marks it closed.
; Evidence: evidence/saveerr_probe.out.
file_close0:
                xor     a
                call    ms_blk
                ret     z
                cp      4
                jr      z,fc0_mark
                cp      2
                jr      nz,fc0_close        ; one that is read
                ld      (hl),4
fc0_close:
                xor     a
                jp      fch_do_close_ch
fc0_mark:
                ld      (hl),0
                ret

; file_line -- a line of the text in file 0 into LINEBUF, and into the program. A line that is too long goes on as another one. At the end
; the file is closed, and FILNAM's first byte says whether the program runs.
file_line:
                ld      hl,LINEBUF
fll_byte:
                push    hl
                call    arl_getbyte
                pop     hl
                jr      c,fll_end
                cp      $0A
                jr      z,fll_byte
                cp      $0D
                jr      z,fll_line
                ld      c,a
                ld      a,l
                cp      low (LINEBUF+LINEMAX)
                jr      nz,fll_put
                push    bc
                call    fll_store
                pop     bc
                ld      hl,LINEBUF
fll_put:
                ld      (hl),c
                inc     hl
                jr      fll_byte
fll_line:
                call    fll_store
                jp      repl_quiet
fll_end:
                ld      a,l
                cp      low LINEBUF
                jr      z,fll_close
                call    fll_store           ; the last line has no Return
                call    H_MAIN
fll_close:
                xor     a
                call    fch_do_close_ch
                call    out_scr             ; no file is in use any more
                ld      a,(FILNAM)
                or      a
                jp      nz,run_prog
                jp      repl
fll_store:                                  ; the text up to HL: an empty line is nothing, a line without a number is an error
                ld      (hl),0
                ld      hl,LINEBUF
                call    skipsp_test
                ret     z
                cp      '0'
                jr      c,fll_direct
                cp      '9'+1
                jp      c,dl_file
fll_direct:
                call    dl_crunch
                ld      hl,TOKBUF-1
                ld      (SAVTXT),hl
                xor     a
                call    fch_do_close_ch
                ld      a,57                ; Direct statement in file
                jp      raise_error
