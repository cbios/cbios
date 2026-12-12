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
; scratchpad/AE_bsload_ref.out, scratchpad/AE_pardtarget_ref.out, scratchpad/AE_nulodepth_ref.out.

; mpd_div -- A = the drive. When BASIC's slot 3 is the word BSAVE's or BLOAD's name parse returns to (the call,
; not the statement: a THEN clause or a nested call is told apart as on the reference), it := BSV_STUB, a CALLF
; to bsv_go. Called from ms_pard with one word pushed (so the handler's entry SP is 8 above this routine's
; after its two pushes). HL, DE kept.
; Evidence: scratchpad/AE_pardret_ref.out, scratchpad/AE_pardcaller_ref.out.
mpd_div:
                push    hl
                push    de
                ld      (BSV_DRV),a
                ld      hl,8+6+6+1          ; the handler's entry SP, the inter-slot frame, slots 0..2, high byte
                ld      a,(HOOK_SLOT)
                rla
                jr      nc,mdv_n
                ld      l,8+14+6+1          ; the frame of an expanded slot
mdv_n:
                add     hl,sp
                ld      a,(hl)
                cp      HO_BSAVE_RET >> 8   ; BLOAD's word has the same high byte
                jr      nz,mdv_out
                dec     hl
                ld      a,(hl)
                sub     HO_BLOAD_RET & $FF  ; BLOAD: 0
                jr      z,mdv_ok
                cp      (HO_BSAVE_RET - HO_BLOAD_RET) & $FF
                jr      nz,mdv_out          ; BSAVE: $CC, bit 7 set and bits 0, 1 (,R ,S) clear
mdv_ok:
                ld      (BSV_FL),a
                ld      de,BSV_STUB
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ex      de,hl
                ld      de,bsv_go
                call    install_hook        ; RST 30h / this ROM's slot / bsv_go / RET
mdv_out:
                pop     de
                pop     hl
                ret

; bsv_go -- the second entry, through BSV_STUB: HL = the text past the name (measured: on its `,`). BSAVE name, start, end [, exec] [, S] or
; BLOAD name [, R] [, S] [, offset]: `R` and `S` set BSV_FL's bits, each address goes to the next BSV_ARG
; word (FRMQNT: -32768..65535), through a pointer kept on the stack. The statement ends through fb_stmt_end.
bsv_go:
                ei
                ld      de,0
                ld      (BSV_ARG),de        ; BLOAD's offset unless given (the stub is spent)
                ld      de,BSV_ARG
                push    de                  ; [the next address's word]
bsv_opt:
                call    skip_sp
                cp      ','
                jr      nz,bsv_args
                inc     hl
                call    skip_sp
                and     $DF
                ld      c,1
                cp      'R'
                jr      z,bsv_fl
                inc     c
                cp      'S'
                jr      z,bsv_fl
                ld      ix,$542F            ; FRMQNT: DE = the address
                call    CALBAS
                ex      (sp),hl
                ld      (hl),e
                inc     hl
                ld      (hl),d
                inc     hl
                ex      (sp),hl
                jr      bsv_opt
bsv_fl:
                inc     hl
                ld      a,(BSV_FL)
                or      c
                ld      (BSV_FL),a
                jr      bsv_opt
bsv_args:
                or      a                   ; the statement must end here, before any file is touched:
                jr      z,bsv_end           ; `BSAVE "T.BIN",&HC000,&HC00F,SX` is Syntax error with no T.BIN made
                cp      ':'                 ; (the CF-3300: probes/disk/disk_probe_bsavevar.py, row svar)
                jp      nz,hkd_syn
bsv_end:
                pop     de                  ; past the last address's word
                push    hl                  ; the text, for the statement's end
                ld      a,(BSV_FL)
                rla
                jp      nc,bld_go
                ld      a,e
                sub     low BSV_ARG         ; 2 x the addresses given
                cp      4
                jp      c,hkd_syn           ; BSAVE needs a start and an end
                jr      nz,bsv_open
                ld      hl,(BSV_ARG)
                ld      (BSV_ARG+4),hl      ; the execution address is the start unless given
bsv_open:
                call    bsv_chk             ; may raise 5, before the file is made
                ld      a,2
                call    bin_open
                ld      a,$FE               ; the binary file's marker
                call    dout_put
                ld      hl,BSV_ARG
                ld      b,6
bsv_hdr:
                ld      a,(hl)
                call    bsv_put
                inc     hl
                djnz    bsv_hdr
                ld      hl,(BSV_ARG)
bsv_lp:
                ld      a,(BSV_FL)
                and     2
                ld      a,(hl)
                call    nz,$004A            ; RDVRM: ,S saves VRAM
                call    bsv_put
                ld      de,(BSV_ARG+2)
                or      a
                sbc     hl,de
                add     hl,de
                inc     hl
                jr      nz,bsv_lp
                call    msc_fin
bin_end:
                call    ms_close
                ld      hl,$C9E1            ; `pop hl / ret` for ,R (the addresses are spent)
                ld      (BSV_STUB),hl
                pop     hl
                ld      a,(BSV_FL)
                and     $81
                dec     a
                jp      nz,fb_stmt_end      ; all but BLOAD ,R
                ld      sp,(SAVSTK)         ; ,R: the program runs with BASIC in page 1, then the statement ends
                ld      de,$4601            ; NEWSTT
                push    de
                push    hl
                ld      de,BSV_STUB
                push    de
                ld      de,(SAVENT)
                push    de
                jp      hfx_page
