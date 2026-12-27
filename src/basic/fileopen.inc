; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; fileopen.inc -- file_open, the one routine that opens a file, on any device.
; CLEAN-ROOM: own code. What a disk ROM's H.NULO is given was measured (docs/archive/disk/disk-basic-hooks.md), and which modes a device takes
; as well (evidence/fileflow_probe.out).

; file_open -- open file A on the device D in mode E (1 in, 2 out, 4 random, 8 append, $80 a SAVE of tokens), its name in FILNAM. Out:
; PTRFIL = the file's block, which has the device and the mode; HL kept. file_open0: file 0.
file_open0:
                xor     a
file_open:
                push    hl                  ; [the text]
                call    fch_check_nz        ; B = A; Bad file number past MAXFILES
                call    ms_blk              ; HL = the block
                ld      a,54                ; File already open
                jp      nz,raise_error
                ld      a,b
                pop     bc                  ; H.NULO's handler drops its own return word and two more: the text comes back in HL, and it
                ld      ix,fop_back         ; goes on at the word below those
                push    ix
                push    bc
                push    af                  ; the file number, which a handler reads here
                ld      a,d
                scf                         ; as BASIC calls it; one handler refuses the call otherwise
                call    H_NULO              ; for every device, as on the references; a drive's does not come back
                pop     af
; BASIC's own devices, and the cartridges'.
                push    hl
                inc     hl
                inc     hl
                inc     hl
                inc     hl
                ld      (hl),d
                xor     a
                inc     hl
                ld      (hl),a
                inc     hl
                ld      (hl),a
                inc     hl
                ld      (hl),a
                pop     hl
                push    hl
                ld      (GRP_HDR),a
                inc     d
    IF DEFINED TURBOR_BASIC
                jr      z,fop_bad           ; no cassette
    ELSE
                jr      z,fop_cas
    ENDIF
                dec     d
                xor     a
                call    ext_call            ; GRP:, CRT:, LPT: or a cartridge's: the mode is set there
                pop     hl
                jr      fop_ptr
fop_bad:
                jp      pdf_badname
fop_done:
                pop     hl
                ld      (hl),e
fop_ptr:
                ld      (PTRFIL),hl
                pop     hl
fop_back:
                ei
                ret
    IF NOT DEFINED TURBOR_BASIC
fop_cas:
                ld      a,e
                cp      4
                jr      nc,fop_bad          ; the tape is read or written
                push    de
                dec     e
                jr      nz,fop_caso
                ld      c,ASCII_ID
                call    cas_find
                call    TAPIOF
                xor     a
                ld      (CASPRV),a          ; no byte given back yet
                jr      fop_casx
fop_caso:
                ld      a,ASCII_ID
                call    cas_head
fop_casx:
                pop     de
                jr      fop_done
    ENDIF
