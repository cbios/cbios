; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; extdev.asm -- devices of cartridges: OPEN "NAME:" and the statements on such a file.
;
; A ROM with a DEVICE word in its header (bit 6 of its SLTATR entry) is asked whether a name is its own: the word at
; $4006 or $8006 is called in its slot with A = $FF and the name, upper case and 0-terminated, in PROCNM. CF = 1: no.
; CF = 0: A = the device's number, 0 to 3. The file's block then has at +4
;
;   the place of the ROM in SLTATR * 4 + the number          $10 .. $FB
;
; where a disk file has its drive (0 .. 8) and BASIC's own devices $FC and up. A cartridge's file goes the way of a disk file, and blk_ext tells them apart where the disk ROM's
; hook would be called. The handler is called with HL = the block, DEVICE = the number and A = what is asked:
;
;    0  OPEN: E = 1 INPUT, 2 OUTPUT, 4 neither, 8 APPEND; D = the value at +4. It sets PTRFIL and the block's mode
;    2  CLOSE                       6  write the byte in C
;    4  GET (B = 0) or PUT ($80):   8  read a byte into A; CF = 1: the end
;       DE = the text after the    10, 12, 14, 16  LOC, LOF, EOF, FPOS: the value in DAC, its type in VALTYP
;       file number; HL past it    18  take back the byte in C
;
; Clean-room: the header's word and the function numbers are the MSX2 Technical Handbook's; the registers, the order of
; the calls and the block's bytes were measured on the VG-8020 and the CF-3300 with a cartridge of our own
; (evidence/devcart_probe.py). See basic/PROVENANCE.md.


; inp_inlin / inp_qinlin -- LINE INPUT's and INPUT's typed line (basic/input.asm). Ctrl-C or Ctrl-STOP breaks and does not come back.
; With a program from a cartridge (BASROM), or a STOP trap, it counts as an empty line.
inp_inlin:
                call    INLIN
                jr      inp_brk
inp_qinlin:
                call    QINLIN
inp_brk:
                ret     nc
                ld      a,(BASROM)
                or      a
                ret     nz
                push    hl
                call    stop_trap           ; basic/program.asm
                pop     hl
                jp      nz,iscntc           ; the trap hears of CTRL-STOP now, not of CTRL-C
                xor     a
                ld      (INTFLG),a
                ld      hl,(SAVTXT)         ; CONT asks again
                jp      do_break            ; what was typed behind the CTRL-C stays in the key buffer

err_texts:      db      0
                db      NEXT_TOKEN,EW_WITHOUT,FOR_TOKEN,0       ; 1 NEXT without FOR
                db      "Syntax",EW_ERROR,0                     ; 2 Syntax error
                db      RETURN_TOKEN,EW_WITHOUT,GOSUB_TOKEN,0   ; 3 RETURN without GOSUB
                db      EW_OUTOF,DATA_TOKEN,0                   ; 4 Out of DATA
                db      EW_ILLEGAL,EW_FUNCTION," c",EW_AL,"l",0 ; 5 Illegal function call
                db      "O",EW_VERFLOW,0                        ; 6 Overflow
                db      EW_OUTOF,"memory",0                     ; 7 Out of memory
                db      EW_UNDEFINED,"l",EW_IN,"e n",EW_UMBER,0 ; 8 Undefined line number
                db      "Subscrip",EW_T,"ou",EW_T,"of range",0  ; 9 Subscript out of range
                db      "Redimensioned array",0                 ; 10 Redimensioned array
                db      "Division by z",EW_ER,"o",0             ; 11 Division by zero
                db      EW_ILLEGAL," d",EW_IRECT,0    ; 12 Illegal direct
                db      "Type mismatch",0                       ; 13 Type mismatch
                db      EW_OUTOF,"s",EW_TRING,"space",0         ; 14 Out of string space
                db      "S",EW_TRING,"too long",0               ; 15 String too long
                db      "S",EW_TRING,"formula too comp",EW_LE,"x",0 ; 16 String formula too complex
                db      "Can'",EW_T,CONT_TOKEN,"INUE",0         ; 17 Can't CONTINUE
                db      EW_UNDEFINED,"us",EW_ER,EW_FUNCTION,0   ; 18 Undefined user function
                db      "Device I/O",EW_ERROR,0                 ; 19 Device I/O error
                db      "V",EW_ER,"ify",EW_ERROR,0              ; 20 Verify error
                db      "No ",RESUME_TOKEN,0                    ; 21 No RESUME
                db      RESUME_TOKEN,EW_WITHOUT,EW_ER,"ror",0   ; 22 RESUME without error
                db      "Unpr",EW_IN,"tab",EW_LE,EW_ERROR,0     ; 23 Unprintable error
                db      "Miss",EW_IN,"g op",EW_ER,"and",0       ; 24 Missing operand
                db      "L",EW_IN,"e buff",EW_ER," o",EW_VERFLOW,0 ; 25 Line buffer overflow
                db      FIELD_TOKEN," o",EW_VERFLOW,0           ; 50 FIELD overflow
                db      "Int",EW_ER,"n",EW_AL,EW_ERROR,0        ; 51 Internal error
                db      EW_BADFILE,EW_UMBER,0                   ; 52 Bad file number
                db      EW_FILENOT,"found",0                    ; 53 File not found
                db      "F",EW_ILE,EW_AL,"ready open",0         ; 54 File already open
                db      "Inpu",EW_T,"pas",EW_T,"end",0          ; 55 Input past end
                db      EW_BADFILE,"ame",0                      ; 56 Bad file name
                db      "D",EW_IRECT," statemen",EW_T,EW_IN," fi",EW_LE,0 ; 57 Direct statement in file
                db      "Sequenti",EW_AL," I/O only",0          ; 58 Sequential I/O only
                db      EW_FILENOT,OPEN_TOKEN,0                 ; 59 File not OPEN

; --- auto_num: the number of the next line, for AUTO --------------------------
; docs/spec-basic-editverb.md §3.3. AUTFLG becomes the character behind the number: a space, or `*` when
; the line exists. The line is read from column 1 on, so the number is part of it; dispatch_line drops the
; `*`. Clobbers all.
auto_num:
                ld      de,(AUTLIN)
                push    de
                call    list_num
                pop     bc
                call    find_line_bc        ; CF set = that line exists
                ld      a,' '
                jr      nc,an_mark
                ld      a,'*'
an_mark:
                ld      (AUTFLG),a
                rst     $18
                ret

; --- ex_next: NEXT [<variable>[,<variable>]...] ----------------------------------
; A loop is found by the address of its variable, so an array element matches none, though
; its subscript is worked out: `NEXT A(99)` is Subscript out of range. A variable that does
; not exist is made, as any other target. The search goes up from SAVSTK, the newest frame,
; as long as the frames are FORs: the innermost GOSUB ends it. The loops inside the one found are closed; if none is, all stay.
; `NEXT B,A` is `NEXT B : NEXT A`; the comma is read only when B's loop has ended.
ex_next:
                jr      nz,nx_item
                call    nx_first            ; no variable: the newest loop
                jr      nx_have
nx_comma:
                dec     hl
                rst     $10
                ld      de,0                ; `NEXT B,`: matches none
                jr      z,nx_find
nx_item:
                call    ptr_named           ; DE = the variable's value
nx_find:                                    ; DE = the variable's value, HL = the cursor
                call    nx_first
nx_scan:
                push    hl
                call    pu_deref_body       ; the address of its variable's value
                rst     $20
                pop     hl
                jr      z,nx_found
                ld      bc,FOR_FRAME
                add     hl,bc
                call    nx_more
                jr      nx_scan

; nx_first: the cursor HL waits in TEMP, as on the references; HL = the newest frame, checked as nx_more does. Keeps BC, DE.
; nx_more: back if a FOR frame is at HL, else NEXT without FOR. Keeps BC, DE, HL.
nx_first:
                ld      (TEMP),hl
                ld      hl,(SAVSTK)
nx_more:
                ld      a,(hl)
                cp      FOR_TOKEN
                ret     z
                ld      a,1
                jp      raise_error

; HL = the frame. Its fields are read in their order.
nx_found:
                ld      (SAVSTK),hl
nx_have:
                ld      (hl),0              ; while the variable is counted on, the frame is no loop: after an Overflow the originals find
                inc     hl                  ; neither it nor what is under it, though it keeps its space
                ld      e,(hl)
                inc     hl
                ld      d,(hl)              ; DE = the variable's value
                inc     hl
                ld      b,(hl)              ; B = what ends the loop
                inc     hl
                ld      a,(hl)              ; A = the type
                inc     hl
                push    bc                  ; [what ends it]
                cp      2
                jr      nz,nx_real
                ld      bc,FOR_INT
                add     hl,bc
                ld      c,(hl)
                inc     hl
                ld      b,(hl)              ; BC = the step
                inc     hl
                push    hl                  ; [the limit]
                ex      de,hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                or      a
                adc     hl,bc
                jp      pe,err_overflow     ; past the integers: nothing is stored
                ex      de,hl
                ld      (hl),d
                dec     hl
                ld      (hl),e
                pop     hl
                ld      c,(hl)
                inc     hl
                ld      b,(hl)              ; BC = the limit
                inc     hl
                push    hl                  ; [the line]
                ex      de,hl
                ld      d,b
                ld      e,c
                call    cmp16_bits
                jr      nx_test
nx_real:
                push    af
                push    de
                call    ld_arg              ; ARG := the step
                pop     de
                pop     af
                push    hl                  ; [the limit]
                push    af
                push    de
                ex      de,hl
                ld      bc,DAC
                call    opd_dbl             ; DAC := the variable
                call    fp_add
                pop     de
                pop     af
                push    af
                push    de
                cp      8
                jr      z,nx_put
                ld      hl,DAC              ; a single: the digits past the sixth are cut off, not rounded, as on the originals
                call    dbl_tail
nx_put:
                pop     de
                pop     bc
                ld      c,b                 ; 4 or 8, its size too
                ld      b,0
                ld      hl,DAC
                ldir
                pop     hl
                call    ld_arg              ; ARG := the limit
                push    hl                  ; [the line]
                call    fp_cmp
nx_test:                                    ; A = 1 / 2 / 4: the variable <, =, > the limit
                pop     hl
                pop     bc
                cp      b
                jr      z,nx_end
                ex      de,hl
                ld      hl,(SAVSTK)
                ld      (hl),FOR_TOKEN
                ex      de,hl
                ld      e,(hl)              ; on with the body
                inc     hl
                ld      d,(hl)
                inc     hl
                ld      (CURLIN),de
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jp      go_stmt
nx_end:
                ld      de,4                ; the loop is over: its frame goes
                add     hl,de
                ld      (SAVSTK),hl
                ld      hl,(TEMP)
                call    skip_comma
                jp      z,nx_comma
                jp      go_stmt

; relink: every line's link anew, then the variables start behind the program (MS-BASIC's $4253 too). A line's end is found by its tokens, for
; a constant may hold a 0. relink_from: only from the line at HL on.
relink:
                ld      hl,(TXTTAB)
                call    relink_from
                jp      vars_reset

; usr_ret (the USR routine's return, ev_usr's continuation) sits here to fill the pad in front of the FRMQNT pin.
; ATTR$ is an extension's: HL = the text, on the word, A = the word's token. The extension drops the word under H.ATTR and returns with its
; value in DAC, the type in VALTYP and HL behind what it read. Evidence: evidence/hookadd_probe.out.
attr_hook:
                ld      a,ATTR_TOKEN
                call    H_ATTR
                jp      err_illegal

; --- cxt: CHRGTR for code outside BASIC, docs/bios/CHRGTR.md. A number in the text is read as a whole, as on the originals: CONSAV := the
; token, CONTYP := the type, CONLO := the value, CONTXT := the text behind it, A = the token and HL = $46E6. The ROM holds two marks there:
; CON_TOKEN gives CONSAV again, and CONX_TOKEN behind it goes on at CONTXT. BASIC's own RST $10 leaves HL on the token in the text.
cxt:
                rst     $10
                push    af
                cp      CON_TOKEN
                jr      z,cxt_con
                cp      CONX_TOKEN
                jr      z,cxt_on
                sub     OCT_TOKEN
                cp      ' '-OCT_TOKEN
                jr      c,cxt_num
                pop     af
                ret
cxt_on:
                pop     af
                ld      hl,(CONTXT)
                dec     hl
                jr      cxt
cxt_num:
                push    de
                push    bc
                ld      a,(hl)
                ld      (CONSAV),a
                push    hl
                inc     hl
                call    tsk_low
                ld      (CONTXT),hl
                pop     de
                or      a
                sbc     hl,de
                dec     hl                  ; the value's bytes: 0 for a digit, else 1, 2, 4 or 8
                ld      b,h
                ld      c,l
                ex      de,hl
                inc     hl
                ld      a,(CONSAV)
                sub     INT_DIGIT_BASE      ; a digit's value; the others write over it
                ld      de,CONLO
                ld      (de),a
                ld      a,c
                or      a
                jr      z,cxt_int
                ldir
                cp      2
                jr      nc,cxt_type
cxt_int:
                xor     a
                ld      (CONLO+1),a
                ld      a,2
cxt_type:
                ld      (CONTYP),a
                pop     bc
                pop     de
                ld      hl,con_marks
cxt_con:
                pop     af
                ld      a,(CONSAV)
                or      a
                ret

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    3
                include "basic/circle.asm"
    ELSE
MCL_PART        defl    50
                include "basic/mcl.asm"
    ENDIF
; slt_word -- HL = an entry of SLTATR, A = 4 or 6: IX = that word of the ROM's header, IYh = its slot, for CALSLT.
slt_word:
                push    af
                call    slt_slot
                ld      b,a
                pop     af
                ld      l,a
                ld      a,b
                call    search_roms_read    ; DE = the word; A is kept
                push    de
                pop     ix
                push    af
                pop     iy
                ret

; ext_call -- the handler of the file whose block is at HL: A = the function, C, B, DE as it wants them. Out: what
; it returns; IX and IY are lost. PTRFIL is the block while a byte goes or comes or the file is closed, as in MS-BASIC, and what
; it was after that. For GRP:, CRT:, LPT: and CAS: it is H.GEND that is called, with the same registers. An extension that drops one word has
; done it; else BASIC does it: OPEN sets the mode, CLOSE has nothing to do, a byte is printed, and the rest is an error.
; Evidence: evidence/devhook_probe.out.
ext_call:
                ld      ix,(PTRFIL)
                push    ix                  ; [PTRFIL]
                push    af
                or      a
                jr      z,exc_ptr
                sub     10
                cp      8
                jr      c,exc_ptr           ; LOC .. FPOS
                ld      (PTRFIL),hl
exc_ptr:
                call    blk_dev             ; its number + 4, so the same low two bits, and the rest one more
                jr      c,exc_own
                push    bc
                push    de
                push    hl
                ld      b,a
                and     3
                ld      (DEVICE),a
                ld      a,b
                rrca
                rrca
                and     $3F
                add     a,(low SLTATR) - 1  ; slt_slot looks at L only
                ld      l,a
    IF DEFINED MSX2_BASIC
                push    hl
                call    slt_slot
                ld      hl,EXBRSA
                cp      (hl)
                pop     hl
                jr      z,exc_ramdisk
    ENDIF
                ld      a,6
                call    slt_word
                pop     hl
                pop     de
                pop     bc
                pop     af
                call    CALSLT
exc_end:
                ei
                pop     ix
                ld      (PTRFIL),ix
                ret
    IF DEFINED MSX2_BASIC
exc_ramdisk:                                ; the sub-ROM's RAM disk: no look in the header for each byte
                pop     hl
                pop     de
                pop     bc
                pop     af
                call    exr_go
                jr      exc_end
    ENDIF
exc_own:
                pop     af
                call    exc_hook
                jr      exc_end

; gp_ext -- GET / PUT on a cartridge's file: HL = the block, [the text] [the verb].
gp_ext:
                pop     de
                pop     af
                cpl                         ; GP_VERB_GET has bit 7, GP_VERB_PUT not
                and     $80
                ld      b,a
                ld      a,4
                jp      ext_call            ; HL = the text, as the handler leaves it
