; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; input.asm -- INPUT and LINE INPUT from the keyboard, plus a few unrelated routines that live in
; this region: WAIT, isc_slow and stop_pause (CTRL-STOP and STOP, for ISCNTC and CKCNTC), EOF, LOF and LOC of a disk file (basic/mschan-len.inc), ary_new and ary_size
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

; --- lin_console: LINE INPUT from the keyboard: the whole typed line into one string variable -------------
; Evidence: evidence/crossreg_probe.py@664c0bb87.
lin_console:
                call    inp_prompt
                call    str_target_parse
                push    hl
                push    de                  ; [the cursor][the target]
                call    inp_inlin           ; basic/basicrom.asm
                pop     de
                call    buf_string
                pop     hl
                ret

; stop_pause -- STOP's pause, isc_slow's:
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

msg_extra:      db      "?Extra ignored",13,10,0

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
                ld      a,(FACTYP)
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
                ld      a,(DIMFLG)
                and     2                   ; $EF or 0: the word DIM holds for FRE does not count here
                add     a,low (-STK_ALLOC_RESERVE)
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
                jr      nc,exp_pad
                xor     a                   ; already past n: nothing
                jr      exp_pad
exp_spc:
                call    exp_pos_arg
exp_pad:                                    ; A = how many spaces
                or      a
                ld      b,a
                call    nz,pcz_pad          ; emit B spaces (shared with comma zones)
                jp      exp_stmt_end        ; at the end of the statement there is no new line, as after a `;`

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

; chan_use -- `#n,` of PRINT, INPUT and LINE INPUT, HL on the `#`: PTRFIL = the file's block, A = its mode, HL behind
; the comma, DE = the block. A bad number 5 or 52, not open 59.
chan_use:
                call    file_num
                rst     $08                 ; ERR 2 before the channel is looked at: `PRINT#1` alone, `PRINT#1;A`
                db      ','
                call    fch_check
                push    hl
                call    fch_use
                ex      de,hl
                pop     hl
                ret
                include "basic/renum.asm"
                include "basic/locate.asm"
                include "basic/math-trig.asm"
; str_two: two strings are used up, the newer temporary first. HL = the word that keeps the left one (str_hold), (STRPTR) = the right one
; -> HL, DE = their descriptors; only the stack's entry and the heap's edge move, the bytes stay. Keeps BC.
str_two:
                call    str_resolve
                ld      de,(STRPTR)
                call    str_release_top
                ld      (STRPTR),hl
                jp      str_release_top
                ds      $6627 - $, $00
ms_strini_ent:                              ; $6627: STRINI
                jp      ms_strini

