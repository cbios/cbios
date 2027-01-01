; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; BSAVE and BLOAD on a disk file, on any MS-BASIC.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.

; MS-BASIC has no hook for BSAVE / BLOAD's transfer: its own code knows only the cassette. As on the
; reference, H.PARD takes the statement over: when the name is a disk name (a drive prefix, or no device
; at all) and the word that returns from BASIC's parse of the name (BASIC's stack slot 3 at H.PARD) is
; BSAVE's or BLOAD's, that word is pointed at a CALLF stub in RAM (BSV_STUB), so the parse returns into
; this ROM's bsv_go with HL past the name. The two words are measured once on MSX BASIC 1.0 (HO_BSAVE_RET,
; HO_BLOAD_RET); deciding from the call, not the statement text, is what keeps a THEN clause and a name
; parsed by a nested call right. The reference's word is not a hook cell (H.PARD, NULO,
; GETP and $FEB7 measured unequal), so where it returns to is its own; then it fires NULO, GETP and NTFL.
; Evidence: disk/docs/hooks/H.PARD.md (only BSAVE and BLOAD have slot 3 changed by H.PARD),
; evidence/AE_bsload_ref.out, evidence/AE_pardtarget_ref.out, evidence/AE_nulodepth_ref.out.

; bsv_go -- the second entry, through BSV_STUB: HL = the text past the name (measured: on its `,`).
;   BSAVE name, start, end [, exec | , S]
;   BLOAD name [, R | , S] [, offset]
; A letter is an option in that one place only: `BSAVE "A",S,E` has two variables. An address is FRMQNT's (-32768..65535).
; The statement ends as bin_fin says (disk/kernel-rdblk.asm). Evidence: evidence/binform_probe.out (every form on five reference machines).
bsv_go:
                ei
                ld      a,(BSV_VERB)
                rla
                jr      nc,bld_go
                call    bsv_num
                ld      (SAVENT),de         ; the execution address is the start unless given
                push    de                  ; [the start]
                call    bsv_num
                ld      (SAVEND),de
                call    bsv_arg
                ld      c,0
                jr      nz,bsv_rng          ; no third argument
                ld      c,a
                cp      'S'
                inc     hl
                jr      z,bsv_rng
                dec     hl
                call    hkd_num
                ld      (SAVENT),de
                ld      c,0
bsv_rng:
                pop     de
                push    de
                push    hl
                ld      hl,(SAVEND)
                call    bsv_chk             ; may raise 5, before the file is made
                pop     hl
                call    hkd_end
                pop     de
                push    hl                  ; [the text] for the statement's end
                push    bc                  ; [the letter] C = `S` or 0
                push    de                  ; [the start]
                ld      a,2
                call    bin_open
                pop     de
                ld      hl,(SAVENT)
                push    hl
                ld      hl,(SAVEND)
                push    hl
                push    de                  ; the header's three words, as the file has them,
                ld      a,$FE               ; and the binary file's marker below them
                push    af
                ld      de,7
                call    wr_sp               ; one WRBLK, from the stack: file 0's buffer stays as a program has it
                pop     af
                pop     de                  ; the start
                pop     hl                  ; the end
                pop     bc
                pop     bc                  ; the letter
                ld      a,c
                call    bin_len             ; HL = the bytes, DE = the start
                jp      nz,bld_vram         ; ,S: through the free RAM, as BLOAD ,S
                xor     a
                ld      (FLBMEM),a
                call    wr_blk              ; the RAM, one WRBLK straight from the start (the CF-3300's last)
                jp      bin_end
; bsv_arg -- Z: a `,` was there, HL on the argument's first character, in A. NZ: no `,`. BC, DE kept.
bsv_arg:
                call    skip_sp
                cp      ','
                ret     nz
                inc     hl
                call    skip_sp
                cp      a
                ret
; BLOAD's arguments; the rest is in disk/kernel-hooks.asm.
bld_go:
                ld      de,0                ; the offset, unless given
                ld      c,e
                call    bsv_arg
                jr      nz,bld_ofs
                cp      'R'
                jr      z,bld_ltr
                cp      'S'
                jr      nz,bld_off
bld_ltr:
                inc     hl
                ld      c,a
                call    bsv_arg
                jr      nz,bld_ofs
bld_off:
                                            ; (disk/kernel.asm)
; bld_num -- bld_go's end (disk/kernel-binio.asm): the offset. BC kept.
bld_num:
                push    bc
                call    hkd_num
                pop     bc
; bld_go -- BLOAD (disk/kernel-binio.asm): the header, then the bytes into RAM or VRAM; the text pushed. As the
; CF-3300's Disk BASIC reads it (evidence/AE_loadregs.out): the 7-byte header, then ONE RDBLK of the whole length
; straight to the start address; RDBLK reads its whole sectors in place. A first byte other than $FE closes the file and is Bad file mode (61),
; as on the reference (evidence/AE_binio_ref.out). ,S goes to VRAM 256 bytes at a time through the record.
bld_ofs:
                call    hkd_end
                ld      (SAVENT),de         ; until the header is read
                push    hl                  ; the text, for the statement's end
                ld      a,c
                rra
                sbc     a,a
                cpl
                and     c                   ; the letter, 0 for `S`
                ld      (RUNBNF),a
                xor     a
                ld      (FLBMEM),a
                push    bc                  ; [the letter]
                ld      a,1
                call    bin_open            ; IX = the row; the first byte is held
                call    din_held
                ld      a,(hl)
                cp      $FE
                ld      a,61
                jp      nz,msn_fail_x         ; the block closed, then the error
                ld      hl,0
                push    hl
                push    hl
                push    hl
                add     hl,sp
                ex      de,hl
                ld      hl,6
                call    rd_blkc             ; the header's three words onto the stack: file 0's buffer stays as a program has it
                ld      bc,(SAVENT)         ; the offset
                pop     hl
                add     hl,bc
                ex      de,hl               ; DE = the start
                pop     hl
                add     hl,bc               ; the end
                ex      (sp),hl
                add     hl,bc
                ld      (SAVENT),hl         ; the execution address
                pop     hl
                pop     bc                  ; [the letter]
                ld      a,c
                call    bin_len             ; HL = the length, DE = the start
                jp      nz,bld_vram
                call    rd_blkc
                jp      bin_end
; ed_at -- HL := ED_LINE + B.
ed_at:
                ld      a, b
                add     a, low ED_LINE
                ld      l, a
                adc     a, high ED_LINE
                sub     l
                ld      h, a
                ret
