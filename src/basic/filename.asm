; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; filename.asm -- a file's name: the device it names, and the eleven characters in FILNAM. Every statement that takes a file's name comes
; here, the disk ROM's too ($6A0E).
;
; CLEAN-ROOM: own code. What a name becomes, and the hooks on the way, were measured on the VG-8020 and the NMS 8250
; (evidence/filename_probe.py and .out). The hooks' registers and stack words are in disk/docs/hooks.

; str_arg -- the string expression at HL. Out: HL = its text, A = E = the length, TEMP2 = the text behind the expression.
str_arg:
                dec     hl
                rst     $10
                call    str_eval
str_arg_value:                              ; KEY has worked the value out itself
                ld      (TEMP2),hl
                call    fn_str              ; the temporary goes; its bytes stay where they are
                ld      a,(hl)
                ld      e,a
                jp      pu_deref_body

; file_name -- the file's name at HL, a string expression. Out: A = D = the device ($FF CAS:, $FE LPT:, $FD CRT:, $FC GRP:, a drive from 0,
; or a cartridge's, see extdev.asm), E = 0, FILNAM = the name, HL = the text behind the expression. A name that is none: Bad file name.
; BSAVE and BLOAD call it from a fixed place: at H.PARD this routine's return word is the third behind the hook's own, and a disk
; ROM puts its own there.
file_name:
                call    str_arg
                ld      bc,(TEMP2)
                push    bc
                or      a
                jr      z,fnm_bad
                call    file_dev            ; HL = the name, E = its length
                push    af
                ld      c,e
                ld      de,FILNAM
                ld      b,11
                ld      a,c
                or      a
                jr      z,fnm_pad           ; a device alone
                ld      a,(hl)
                cp      '.'
                jr      z,fnm_bad
fnm_next:
                ld      a,c
                or      a
                jr      z,fnm_pad
                dec     c
                ld      a,(hl)
                inc     hl
                cp      ' '
                jr      c,fnm_bad
                cp      '.'
                jr      z,fnm_dot
                ld      (de),a
                inc     de
                djnz    fnm_next
                jr      fnm_end             ; the rest is not looked at
fnm_dot:                                    ; blanks up to the extension; a second point at its start is skipped, a later one is wrong
                ld      a,b
                cp      3
                jr      c,fnm_bad
                jr      z,fnm_next
                ld      a,' '
                ld      (de),a
                inc     de
                dec     b
                jr      fnm_dot
fnm_pad:
                ld      a,' '
                ld      (de),a
                inc     de
                djnz    fnm_pad
fnm_end:
                ld      a,(FILNAM)
                inc     a
fnm_bad_z:
                jp      z,pdf_badname
                pop     af
                ld      d,a
                or      a                   ; H.SAVE and H.MERG are called with these flags
                ld      e,0
                pop     hl
                ret

; file_dev -- the device of the name at HL, E characters. Out: A = the device, HL and E = what is left of the name.
file_dev:
                ld      a,e
                call    H_PARD              ; a disk ROM that finds a drive goes back to our caller, with the same registers
                ld      a,(hl)
                cp      ':'
                jr      nc,fdv_name
                call    H_POSD              ; a disk ROM takes such a name after all, and goes on at fdv_name
fnm_bad:
                xor     a
                jr      fnm_bad_z
fdv_name:
                ld      d,e
                dec     d
                jr      z,msf_node          ; one character is no device
                inc     d
                push    hl
fdv_find:
                ld      a,(hl)
                inc     hl
                cp      ':'
                jr      z,fdv_dev
                dec     d
                jr      nz,fdv_find
                pop     hl
msf_node:                                   ; no device: a disk ROM makes it drive 0; without one it is the tape
                ld      a,$FF
                jp      H_NODE
fdv_dev:
                dec     d
                ld      e,d                 ; what is left
                ex      (sp),hl             ; HL = the device's name
                ld      bc,dev_names
                ld      d,$FF
fdv_try:
                push    hl
fdv_char:
                ld      a,(hl)
                call    upcase
                push    hl
                ld      h,b
                ld      l,c
                cp      (hl)
                pop     hl
                jr      nz,fdv_skip
                inc     bc
                inc     hl
                cp      ':'
                jr      nz,fdv_char
                pop     hl
                ld      a,d
                pop     hl
                ret
fdv_skip:                                   ; the next one in the list
                ld      a,(bc)
                inc     bc
                cp      ':'
                jr      nz,fdv_skip
                pop     hl
                dec     d
                ld      a,d
                cp      $FB
                jr      nz,fdv_try
                push    de                  ; a cartridge's: its name for them all, at most 15 characters
                ld      de,PROCNM
                ld      b,15
fdv_copy:
                ld      a,(hl)
                inc     hl
                cp      ':'
                jr      z,fdv_ask
                call    upcase
                ld      (de),a
                inc     de
                djnz    fdv_copy
fdv_ask:
                xor     a
                ld      (de),a
                call    ext_ask             ; CF = 1: A = the device
                pop     de
                pop     hl
                ret     c
                jr      fnm_bad
dev_names:
                db      "CAS:"              ; $FF. A turbo R knows the name, and opens nothing on it
                db      "LPT:CRT:GRP:"      ; $FE down to $FC
