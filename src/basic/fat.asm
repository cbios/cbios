; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; fat.asm -- FOR (ex_for) and the place where CONT goes on (cont_record).
;
; CLEAN-ROOM: written from the documented behaviour of MSX BASIC and from black-box
; runs of the original machines (basic/PROVENANCE.md); no ROM was disassembled.

; --- ex_for: FOR <variable>=<start> TO <limit> [STEP <step>] ---------------------
; The variable is made before the start is worked out, as LET does. Start, limit and step become the variable's own type here,
; once: a `%` loop cuts them toward zero and raises Overflow for what it cannot hold, a single one rounds them to six digits.
; The frame has them as doubles, so NEXT has nothing to convert. It is built on the stack as the values come, as on the
; references: the text behind the statement and its line, the limit, the step, and the rest when all is well (docs/control-stack.md).
; Whatever stands behind the last value is a Syntax error when the program goes on from there. An expression keeps its end in TEMP2.
; A `(` behind the name (`FOR A(1)=`) fails the `=` test. Evidence: evidence/forbuild_probe.out, probes/basic/answers/foragain.bas.
ex_for:
                call    req_name_p           ; BC = the name, (FACTYP) = its type; an element is a Syntax error at its `(`
                push    hl                  ; the references have a word more here, which counts for Out of memory
                call    ptg_scalar          ; DE = the variable's value, A = its type
                pop     hl
                call    let_val             ; the start, as LET stores it: the references go through LET's code too
                rst     $08
                db      TO_TOKEN
                rst     $28
                jp      z,err_type          ; a string variable has its start value by now
                push    hl
                call    skip_stmt_tail
                ld      (ENDFOR),hl
                ex      de,hl               ; DE = the body
                ld      hl,(SAVSTK)
fo_scan:                                    ; a loop that this same FOR opened before goes, with all loops inside it
                ld      a,(hl)
                cp      FOR_TOKEN
                jr      nz,fo_new           ; a GOSUB, or no frame at all
                ld      bc,FOR_FRAME-2
                add     hl,bc
                ld      a,(hl)
                inc     hl
                ld      b,(hl)
                inc     hl
                sub     e
                jr      nz,fo_scan
                ld      a,b
                sub     d
                jr      nz,fo_scan
                pop     de
                pop     bc
                ld      sp,hl
                ld      (SAVSTK),hl
                push    bc
                push    de
fo_new:
                ld      de,FOR_ROOM
                call    frame_room
                jp      c,out_of_memory     ; it would reach the variables: Out of memory
                ld      hl,(ENDFOR)
                pop     de
                ex      (sp),hl             ; [the body], in the place of the way back
                ex      de,hl
                ld      de,(CURLIN)
                push    de                  ; [its line]
                push    de                  ; (the references keep the loop's type there: `FRE(0)` counts it)
                call    eval
                pop     af                  ; (DE has the value)
                call    for_push            ; [the limit]
                call    set_factyp2         ; no STEP: the integer 1
                ld      a,(hl)
                ld      de,1
                cp      STEP_TOKEN
                call    z,inc_eval
                call    for_push            ; [the step]
                jr      z,for_ends          ; A = 0: `STEP 0` ends never
                rlca
                ld      a,4                 ; a positive step: when the variable is greater
                jr      nc,for_ends
                ld      a,1                 ; a negative one: when it is less
for_ends:
                ld      c,a
                call    for_type
                ld      (FACTYP),a
                ld      b,a
                cp      2
                jr      nz,for_real
                ld      a,6                 ; the rest of an integer loop's 16 bytes
for_pad:
                push    hl
                dec     a
                jr      nz,for_pad
for_real:
                push    bc                  ; [what ends it, the type]
                ld      hl,(TEMP)           ; the variable's value: let_val put it there
                push    hl
                ld      a,FOR_TOKEN
                push    af
                inc     sp
                ld      (SAVSTK),sp
                ld      hl,(TEMP2)
                jp      exec_stmt

; exec_stmt's: a STOP or CTRL-STOP was pressed
es_bl:
                call    skipsp_test         ; CONT goes on at the separator, past the blanks before it
                call    iscntc
                jp      es_next             ; no trap test at this boundary

rp_break:
                ; CTRL-STOP. In: HL = where CONT goes on, 0 for nowhere (CKCNTC). The press is used up: INTFLG 0, and the keyboard buffer empty,
                ; the press's own ^C and what was typed before it. With a STOP trap the program goes on: the trap's event is noted, for
                ; the next look at the traps, HL is kept and Z is reset. Otherwise the break, which does not return.
                ; A press under STOP STOP, or in the trap's handler, cannot fire then; the next STOP ON, or RETURN, counts it in TRAPPEND.
                ; Evidence: evidence/intflg_left_run.out, evidence/breakbuf_probe.out, evidence/ctrlstop_probe.py, evidence/brkcont_probe.out.
                push    hl
                xor     a
                ld      (INTFLG),a
                call    KILBUF
                call    stop_trap
                jr      z,rp_real_break
                call    trap_event          ; the event waits, and counts for the run loop
                pop     hl
                inc     a                   ; 1 or 5: NZ
                ret
rp_real_break:
                pop     hl

; --- do_break: record a CONT resume point and report "Break in <line>" -------
; in: HL = where CONT goes on, a `:` or a line's end byte; CURLIN = the line.
; Prints the break message and ends the run, from any depth.
do_break:
                ld      sp,(SAVSTK)
                call    cont_record         ; the shared record (below); a DIRECT-mode
                                            ; break records and invalidates nothing
                call    scr_plain
                call    ms_crdonz
                ld      hl,brk_msg
                ld      de,(CURLIN)
                jp      say_in_line

; --- cont_record: record a CONT resume point ---------------------------------
; in: HL = where CONT goes on, a `:` or a line's end byte; CURLIN = the line. Clobbers A, DE.
; OLDTXT and OLDLIN are the published cells for it, used as MS-BASIC uses them: OLDTXT = 0 is "Can't
; CONTINUE" (evidence/runcells_probe.out). Every run stop records: STOP and CTRL-STOP, END, an error (the
; failing statement), the program's end. A typed line records nothing and leaves an older point alone; CONT
; does not use it up. RUN, NEW, CLEAR, MAXFILES and a program edit clear it.
                                            ; (cont_record lives in basic/fat.asm in
                                            ; the shipping build)

; DRAW and PLAY's parts here
    IF DEFINED MSX2_BASIC
CIRCLE_PART     defl    10
                include "basic/circle.asm"
MCL_PART        defl    2
                include "basic/mcl.asm"
MCL_PART        defl    18
                include "basic/mcl.asm"
    ENDIF
; cont_record sits here, at the hole before the $6CF3 pin, so
; the `jr`s that span the hole keep their reach. program.asm holds the copies
; assembled when the pins are off.
; Evidence: tools/pin_plan.py.
cont_record:
                ld      de,(CURLIN)
                ld      a,d
                and     e
                inc     a
                ret     z                   ; a typed line: leave the resume point alone
                ld      (OLDTXT),hl
                ld      (OLDLIN),de
                ret

