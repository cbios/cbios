; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; input.asm -- INPUT and LINE INPUT from the keyboard, plus a few unrelated routines that live in
; this region: isc_slow, isc_brk and stop_pause (the ISCNTC / CKCNTC slow path: a
; CTRL-STOP break, or the STOP pause), EOF, LOF and LOC of a disk file (basic/mschan-len.inc), ary_new and ary_size
; (making an array).
;
; `INPUT ["prompt";] var[,var...]` and `LINE INPUT ["prompt";] A$`; the statements begin in basic/files.asm, where
; the forms for a file are. The BIOS leaves the typed line in BUF with a 0 behind it, HL on the comma in front of it
; (BUFMIN), and INPUT's variables take their items from there as READ's do from DATA (basic/read.asm).
; Evidence: evidence/inputbuf_probe.out. Spec: docs/spec-basic-input.md.
;
; Clean-room: original code. INPUT *semantics* (the `;` prompt separator, the
; re-prompt on a bad line) are from the public
; MSX-BASIC language reference. No disassembly.

; --- inp_console: INPUT from the keyboard. HL -> a '"' prompt or the first variable --------
inp_console:
                push    hl
                call    txt_mode            ; INPUT leaves a graphics mode, LINE INPUT does not
                pop     hl
                call    inp_prompt
                push    hl
                call    inp_question
                ex      de,hl               ; DE = the comma in front of the line
                pop     hl
                jr      z,inp_blank
                xor     a
                jp      rdi_start
; inp_more -- the typed line is used up (data_item): `?? ` and another one.
inp_more:
                ld      a,'?'
                call    CHPUT
                call    inp_question
                jp      nz,di_item
                pop     hl                  ; data_item's return
                pop     hl                  ; the text cursor
; Nothing but blanks typed: the statement ends, and the variables that are left keep their values.
inp_blank:
                ld      c,COLON
                jp      tok_skip_to
; inp_end -- every variable has its item (basic/read.asm). DE = the last one's end: a comma, or the line's end.
inp_end:
                ld      a,(de)
                or      a
                ret     z
                push    hl
                ld      hl,msg_extra        ; `?Extra ignored`
                call    print_msg
                pop     hl
                ret

; --- lin_console: LINE INPUT from the keyboard: the whole typed line into one string variable -------------
; Evidence: evidence/crossreg_probe.py.
lin_console:
                call    inp_prompt
                call    req_letter          ; the target must be a name
                call    str_target_parse
                push    hl
                call    inp_inlin           ; basic/basicrom.asm
                call    buf_string
                pop     hl
                ret

; inp_prompt -- the optional prompt literal and its `;`. Out: HL behind them.
; The separator is checked BEFORE the prompt is shown: a `,` after the literal is a Syntax error, with nothing
; printed first.
; Evidence: evidence/inputcomma_measure.out.
inp_prompt:
                dec     hl
                rst     $10
                cp      '"'
                ret     nz
                inc     hl                  ; past the opening quote
                push    hl                  ; the literal's first char
ipr_scan:
                ld      a,(hl)
                or      a
                jp      z,err_syntax        ; unterminated prompt literal
                inc     hl
                cp      '"'
                jr      nz,ipr_scan
                dec     hl
                rst     $10
                rst     $08
                db      ';'
                ex      (sp),hl
ipr_show:
                ld      a,(hl)
                inc     hl
                cp      '"'
                jr      z,ipr_done
                call    CHPUT               ; echo the prompt char to the screen
                jr      ipr_show
ipr_done:
                pop     hl
                ret

; inp_question -- `? ` and the typed line. Out: HL = the comma in front of it, Z: nothing but blanks. Does not come back
; from Ctrl-C and Ctrl-STOP.
inp_question:
                call    inp_qinlin          ; basic/basicrom.asm
                push    hl
                rst     $10
                or      a
                pop     hl
                ret

; --- isc_brk: Ctrl-C or Ctrl-STOP while INPUT waits ------------------------
; Answers `Break in <line>` as the VG-8020 does, and CONT asks the question again.
; The break is taken at the INPUT statement's own start (SAVTXT), and from any depth
; the way the error funnel leaves: SP back to the run loop's anchor (SAVSTK, set in
; program and direct mode), do_break's record and message, then the anchor's `ret`.
; isc_slow -- ISCNTC / CKCNTC with INTFLG != 0 (the page-0 front is iscntc,
; basic/biosfnk.asm). 3 -> the break, through isc_brk below (`Break in <line>` with
; SAVTXT, as the VG-8020 does at the USR line). 4 -> STOP's pause: first wait for the
; key UP (NEWKEY row 7, STOP = bit 4; INTFLG re-latches every frame it is down, and
; the VG-8020 does not return from one long press), then INTFLG is cleared and
; waited on: STOP again -> return A = 4 with INTFLG 0, CTRL-STOP -> the break. Any
; other value is returned as read. Interrupts are left ENABLED: the wait needs the
; keyboard interrupt.
; Evidence: evidence/stopinput_a.out.
isc_slow:
                cp      3
                jr      z,isc_brk
                cp      4
                ret     nz
                call    stop_pause          ; A = 4 (resumed, INTFLG 0) or 3 (CTRL-STOP)
                cp      3
                ret     nz                  ; A = 4
isc_brk:
                xor     a
                ld      (INTFLG),a          ; consumed, as the VG-8020's interpreter does
                call    KILBUF
                ld      hl,(SAVTXT)         ; CONT re-runs this INPUT
                jp      do_break            ; record, `Break in <line>`, the run over
; stop_pause -- STOP's pause, shared by ISCNTC (above) and the run loop (exec_stmt):
; INTFLG cleared, then waited on. The pause ends on the NEXT latch, a press OR the
; keyboard's auto-repeat with the key still down; the release is not one (measured
; on the VG-8020: it resumes 36 frames into a held STOP; the interrupt here latches
; the first repeat 36 frames after the press and then every 3).
; Out: A = 4 -> resumed by STOP, INTFLG 0; A = 3 -> CTRL-STOP, INTFLG left 3 for the
; caller's break. Interrupts left ENABLED (the wait needs the keyboard interrupt).
; Evidence: evidence/framelog_key.out.
stop_pause:
                ei
                xor     a
                ld      (INTFLG),a
sp_dn:
                halt
                ld      a,(INTFLG)
                or      a
                jr      z,sp_dn
                cp      3
                ret     z                   ; CTRL-STOP: the caller breaks
                xor     a
                ld      (INTFLG),a
                ld      a,4
                ret

; Placed here to fill the pad ahead of the $3297 pin: a self-contained wrapper
; entered only by `call`; basic/float-arith.asm has the other copy in its ELSE arm.
; Evidence: tools/pin_plan.py.
eval_addr:
                call    eval
                push    hl
                call    fac_to_int_addr
                pop     hl
                ret

msg_extra:      db      "?Extra ignored",0

; ary_new: ary_apply's array does not exist (basic/files.asm). Its size first, in 16 bits or Subscript
; out of range; then the room; then the header. DIM is done; any other use goes on to the element.
ary_new:
                push    bc                  ; [the name]
                ld      hl,2
                add     hl,sp
                push    hl                  ; [the last subscript's place]
                ex      af,af'
                ld      b,a
                ex      af,af'
                ld      a,(VARTYPE)
                ld      l,a
                ld      h,0
aryn_mul:
                ex      (sp),hl
                ld      de,11               ; the size of this dimension
                ld      a,(DIMFLG)
                or      a
                jr      z,aryn_size
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                inc     hl
                inc     de
aryn_size:
                ex      (sp),hl
                call    mul16x16_32
                ld      a,d
                or      e
                jp      nz,ary_oor
                djnz    aryn_mul
                ex      af,af'
                ld      c,a
                ex      af,af'
                ld      a,c
                add     a,a
                add     a,6                 ; the header
                ld      c,a                 ; (B = 0)
                add     hl,bc
                jp      c,out_of_memory
                ld      b,h
                ld      c,l
                ld      hl,(STREND)
                call    var_room
                pop     de
                ex      (sp),hl             ; [the array]
                push    bc
                ld      b,h
                ld      c,l                 ; BC = the name
                pop     de                  ; DE = the whole length
                pop     hl
                push    hl
                call    var_head
                ex      de,hl
                ld      bc,-5
                add     hl,bc
                ex      de,hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                inc     hl
                ex      af,af'
                ld      (hl),a
                ld      b,a
                ex      af,af'
                ld      a,(DIMFLG)
                or      a
                jr      nz,aryn_dim
aryn_ten:
                inc     hl
                ld      (hl),11
                inc     hl
                ld      (hl),a
                djnz    aryn_ten
                pop     hl
                jp      ary_elem
aryn_dim:
                pop     de                  ; DIM: the array is done with, and the subscripts are taken off
aryn_sub:
                pop     de
                inc     de
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                djnz    aryn_sub
                jp      ary_done

; --- TAB( / SPC( : the two PRINT-positioning items ---------------------------
; Measured on the VG-8020 at a pinned WIDTH 40 (docs/cursor-vg8020-characterization.md §4):
;   TAB(n)  absolute 0-based column. If the cursor is already at or past n, do
;           nothing -- no move and no newline.
;   SPC(n)  relative -- emit n spaces.
; Both wrap by ordinary line wrap once the padding runs past the width (TAB(45) ->
; column 5 of the next row); that is pchar's doing, not a special case here.
exp_tab:
                call    exp_pos_arg         ; A = n (0..255); HL past the ')'
                ld      c,a
                call    sink_col            ; A = the active sink's 0-based column
                                            ; (not CSRX: on the printer both
                                            ; references pad from the printer column)
                ld      b,a
                ld      a,c
                sub     b                   ; n - column
                jp      z,exp_loop          ; already exactly AT n -> nothing
                jp      c,exp_loop          ; already PAST n -> nothing, no newline
                jr      exp_pad
exp_spc:
                call    exp_pos_arg
                or      a
                jp      z,exp_loop          ; SPC(0) -> nothing
exp_pad:
                ld      b,a
                call    pcz_pad             ; emit B spaces (shared with comma zones)
                jp      exp_loop

; exp_pos_arg: parse the "(n)" of a TAB(/SPC( item -> A = n, HL past the ')'.
; The token includes the '(', so the argument starts immediately after it.
; get_byte_arg truncates toward zero, ERR 6 (Overflow) outside int16 and ERR 5
; (Illegal function call) in-int16 but negative or >255. Both abort; neither returns.
exp_pos_arg:
                push    hl                  ; a word as the references hold: FRE(0) in the argument counts the stack
                call    inc_eval            ; DE = argument, HL advanced
                pop     bc
                call    get_byte_arg        ; E = n, or abort (ERR 6 / ERR 5)
                rst     $08
                db      ')'
                ld      a,e
                ret
; exp_pos_syn is an alias of err_syntax (`ld a,2 / jp raise_error`); its equ is in
; basic/aliases-early.inc.

; inp_redo: ?Redo from start, then the WHOLE statement again, its prompt
; included (the VG-8020 shows `P1? ` after the ?Redo). SAVTXT is this statement's
; untouched start (exec_stmt captures it on entry), so re-executing it prints the
; prompt as the first time. A bad field on a `??` line comes here too, and starts
; over from the first variable. go_stmt sets the stack.
inp_redo:
                ld      hl,msg_redo
                call    print_msg           ; "?Redo from start" (CRLF emitted)
                ld      hl,(SAVTXT)
                jp      go_stmt
; chan_use -- `#n,` of PRINT, INPUT and LINE INPUT, HL on the `#`: PTRFIL = the file's block, A = its mode, HL behind
; the comma. RANDOM: 61, or Z and A = 0 for a device that takes it. A bad number 5 or 52, not open 59.
chan_use:
                call    file_num
                rst     $08                 ; ERR 2 before the channel is looked at: `PRINT#1` alone, `PRINT#1;A`
                db      ','
                call    fch_check
                push    hl
                call    fch_use
                cp      4
                call    z,rnd_ext
                pop     hl
                ret
                include "basic/renum.asm"
                include "basic/locate.asm"
                include "basic/math-trig.asm"
; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    49
                include "basic/mcl.asm"
MCL_PART        defl    52
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    3
                include "basic/mcl.asm"
MCL_PART        defl    12
                include "basic/mcl.asm"
MCL_PART        defl    20
                include "basic/mcl.asm"
MCL_PART        defl    24
                include "basic/mcl.asm"
MCL_PART        defl    31
                include "basic/mcl.asm"
    ENDIF
free_text:      db      " Bytes free",0      ; basic/title.asm
                ds      $6627 - $, $00
ms_strini_ent:                              ; $6627: STRINI
                jp      ms_strini

