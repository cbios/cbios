; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; An open file under MSX-BASIC: APPEND's resume point, EOF, LOC and LOF.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; msn_app -- APPEND's resume point. The FCB resumes at the last whole record: random record = the size
; rounded down to 256, and that record's bytes are re-loaded into the block. A size that is a whole number
; of records re-loads the last record entire at position 0, its offset one record back, so the next bytes
; overwrite it from its start. A trailing Ctrl-Z is stepped back onto, so the next byte overwrites it
; ("first\r\n\x1a" + APPEND "second" -> "first\r\nsecond\r\n\x1a"). The size field keeps the file's
; size (LOF). IX = the row, the file found (FAT_FIRSTCLUS / FAT_FILESIZE). Raises on a read failure.
; Evidence: evidence/AE_bfiles_u2.out, disk/docs/hooks/H.NULO.md (+6 = $28 for a 41 B file).
msn_app:
                call    set_first           ; the row's first cluster
                ld      hl,(FAT_FILESIZE)
                ld      a,(FAT_FILESIZE+2)
                ld      (ix+16),l
                ld      (ix+17),h
                ld      (ix+18),a           ; the size, 24 bits (a file may pass 64 KB)
                ld      e,a
                or      h
                or      l
                ret     z                   ; empty: nothing to resume
                ld      a,l
                ld      l,h
                ld      h,e                 ; HL = the size / 256
                or      a
                jr      nz,mna_rr
                dec     hl                  ; a whole last record: re-load it all
mna_rr:
                push    hl
                call    mna_set             ; the random record: that record's start
                call    din_fill            ; its bytes, read as INPUT's: HL = how many (1..256); +28 / +30 set
                pop     de
                jp      c,hkd_chk
                ex      de,hl
                call    mna_set             ; RDBLK moved it on
                push    de
                call    rnd_rec
                pop     bc
                add     hl,bc
                dec     hl
                ld      a,(hl)              ; the last byte
                cp      $1A
                jr      nz,mna_pos
                dec     bc                  ; a Ctrl-Z: the next byte goes ON it
mna_pos:
                call    dout_pos
                ld      (hl),c              ; the position in the record (0 for a whole one)
                ret
; mna_set -- the random record := HL * 256. Clobbers HL.
mna_set:
                ld      (ix+35),h
                ld      h,l
                ld      l,0
                jp      set_rr

; rnd_loc -- the row's random record +33..36 := GP_RECNO (32 bits; out: DE = row+33). LOC is
; the row's random record, where the CF-3300's FCB keeps it (+33 = 2 after `GET#1,2`), read
; unsigned by main's LOC and by the bare GET / PUT form. ms_dget sets it to n - 1 before the
; I/O and to n after it succeeds, as the CF-3300 (PUT #1,1E9: Disk full, LOC 999999999;
; PUT 5 then GET 9: Input past end, LOC 8). The record's own k = n - 1 is therefore what
; frnd_off reads during the I/O.
; IX = the row. Clobbers BC, HL.
rnd_loc:
                push    ix
                pop     hl
                ld      bc, 33
                add     hl, bc
                push    hl
                ex      de, hl
                ld      hl, GP_RECNO
                ld      c, 4
                ldir
                pop     de                  ; DE = row+33 (CF = 0: add's)
                ret
FAR_PART        defl    7
                include "far.asm"
; dout_part -- the FCB at IX's partial last record, if any, to the disk (dout_write; a failure raises).
dout_part:
                call    dout_pos
                ld      a,(hl)
                or      a
                ret     z                   ; the record ended exactly: nothing partial
                ld      l,a
                ld      h,0
                jp      dout_write
; ms_eof -- H.EOF. Contract: disk/docs/hooks/H.EOF.md. The integer goes through MAKINT ($2F99), as the NMS 1200's.
; ms_loc / ms_lof -- H.LOC / H.LOF. Contract: disk/docs/hooks/H.LOC.md, H.LOF.md. LOF reads the FCB's size
; (+16..19), LOC its random record (+33..35).
ms_eof:
                ei                          ; a refill is sector I/O
                ld      a,(hl)
                dec     a
                push    af                  ; [Z: an input file]
                call    ms_row
                pop     af
                call    z,din_peek          ; CF = the end
                sbc     a,a
                ld      l,a
                ld      h,a
                call    $2F99               ; MAKINT: DAC := HL, VALTYP 2
                jr      ms_iy2
; spc_a -- A := the mounted drive's sectors per cluster: its DPB's cluster mask (+6) + 1, where the CF-3300 keeps
; it (no cell of its own). Keeps BC, DE, HL; trashes F.
spc_a:
                push    hl
                push    de
                call    dpb_ptr
                ld      de, 6
                add     hl, de
                ld      a, (hl)
                inc     a
                pop     de
                pop     hl
                ret
; cf_frame -- A := the bytes CALLF leaves on the stack under a hook's handler: 3 words, 7 when this ROM's slot is
; expanded. Only A and F change.
cf_frame:
                ld      a,(HOOK_SLOT)
                rla                         ; Cy = expanded
                sbc     a,a
                and     8
                add     a,6
                ret
                ds      $5183 - $, $00  ; entry at $5183
; k_5183 -- the kernel's CR LF entry: prints CR, then LF, through CONOUT. MSX-DOS's disk-error handler
; calls it straight after the answer key's echo, so the answer ends its row. Out: A = 10, F = $44
; (Z, P/V), as the CF-3300 leaves them; BC, DE, HL, IX, IY kept. Contract: disk/docs/fixed/5183.md.
; Evidence: evidence/CRLF5183_regs.out.
k_5183:
                push    de
                ld      de, $0A0D           ; E = CR, then D = LF
                call    conout_echo         ; the answer's echo ends: no console checks (runtime.asm)
                ld      e, d
                call    conout_echo
                pop     de
                xor     a                   ; F = $44
                ld      a, 10
                ret

ms_loc:
                ld      a,33
                db      $01                 ; ld bc,nn: skips ms_lof's load (BC is dead on this path)
ms_lof:
                ld      a,16
                push    af
                call    ms_row
                pop     af
                push    ix
                pop     hl
                ld      e,a
                ld      d,0
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                call    str_at
                ex      de,hl               ; DE:HL = the value, all 32 bits (LOC after PUT #1,1E9: 999999999)
                call    u32_dbl
                ld      a,8
                ld      (FACTYP),a
ms_iy2:
                ld      iy,2                ; BASIC's return word
                jp      ch_drop
