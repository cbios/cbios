; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; An open file under MSX-BASIC: APPEND's resume point, EOF, LOC and LOF.
; CLEAN-ROOM: every constant, address and algorithm here traces to a public source
; or a black-box oracle probe; nothing is derived from disassembly. See zerobas's disk/PROVENANCE.md.


FAR_PART        defl    7
                include "far.asm"
                ds      $5183 - $, $00  ; entry at $5183
; k_5183 -- the kernel's CR LF entry: prints CR, then LF, through CONOUT. MSX-DOS's disk-error handler
; calls it straight after the answer key's echo, so the answer ends its row. Out: A = 10, F = $44
; (Z, P/V), as the CF-3300 leaves them; BC, DE, HL, IX, IY kept. Contract: disk/docs/fixed/5183.md.
; Evidence: evidence/CRLF5183_regs.out.
k_5183:
                push    de
                ld      de, $0A0D           ; E = CR, then D = LF
                call    conout_body         ; the answer's echo ends: no console checks (runtime.asm)
                ld      e, d
                call    conout_body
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
                call    ms_chn
                call    ms_blk              ; the file looked up again, as on the references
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
; fmt_basic -- the dialogue from BASIC: the work area is ram_room's.
fmt_basic:
                call    ram_room            ; none: DSKFMT answers 14
                ld      b,h
                ld      c,l
                ex      de,hl
                jp      fmt_dlg
; ff_slot -- fat_find's free-slot note: the first $E5 or $00 entry its walk passes goes to DIR_FREE, so FMAKE writes
; its entry there without a second walk, as both references (evidence/AE_dirkeepdos.out, DKM). E = the entry's index.
; Trashes A.
ff_slot:
                ld      a, (DIR_FREE)
                inc     a
                ret     nz                  ; noted already
                ld      a, e
                ld      (DIR_FREE), a
                ret
; --- hk_dski / hk_dsko: DSKI$ / DSKO$ on MS-BASIC's hooks (H.DSKI / H.DSKO), one handler set for both BASICs ---
; Clean-room: the hook cells, CHRGTR / FRMEVL / NEWSTT / ERROR and DSKBUF_PTR are the MSX2 TH's published
; interface; the references are black-box oracles (registers, RAM >= $8000 and screens only).
; Contracts and errors: disk/docs/hooks/H.DSKI.md, H.DSKO.md. DSKO$'s arguments are read through FRMEVL,
; never by hand; DSKI$'s value "" is a length-0 descriptor in DAC itself (DAC+2 -> DAC, VALTYP 3). The
; sector moves with this ROM's own DSKIO; a disk that cannot be read raises the mapped code (DISKOP_ERR).
hk_dski:
                call    hkd_chr             ; HL -> `(`
                cp      '('
                jp      nz, hsy_syn
                call    hkd_chr             ; HL -> the drive
                call    hkd_ds              ; DE = the sector, C = the drive; HL at the byte after it
                cp      ')'
                jp      nz, hsy_syn
                call    hkd_chr             ; past `)`
                push    hl
                call    dtag_clr            ; the buffer is FAT_MBUF (FWBUF), the reference's own geometry
                or      a                   ; a read
                call    dsk_phyd
                ld      hl, FAC + 4         ; "": a length-0 descriptor in DAC itself
                ld      (FAC + 2), hl
                ld      (hl), 0
                ld      a, 3
                ld      (FACTYP), a         ; VALTYP 3
                pop     hl                  ; the text past `)`
; stmt_ret: a STATEMENT hook's end: HL = the text past the statement, SP = the handler's entry SP. It goes back to
; whoever called the statement: BASIC's loop, or a program's own machine code.
; Evidence: evidence/stmtcall_probe.out.
stmt_ret:
                ex      de, hl
                ei
; hk_fn_exit: a FUNCTION hook's exit under any BASIC. The result is in DAC typed by VALTYP; SP = the
; handler's entry SP. It returns through the CALLF, which puts the caller's slots back, the subslot register included: a program
; that has set it with POKE -1 finds its value again, as on the references. BASIC's own `call` word (MS-BASIC's), under the
; CALLF's frame, becomes the address of a RET: the end of WRPRIM ($F385, 7 bytes, page-3 RAM on every BIOS), so what comes
; after it on the stack is next: BASIC's evaluator.
; Evidence: disk/docs/overview/basic-hooks.md, evidence/AE_xcallf.out, evidence/subslot_ref.out.
hk_fn_exit:                                 ; in: DE = the HL BASIC gets back (DSKI$: the text past `)`)
                ld      l, 2
                call    cf_at               ; BASIC's word
                ld      (hl), low ($F385 + 6)
                inc     hl
                ld      (hl), high ($F385 + 6)
                ex      de, hl
                ret
; bb_setrnd -- SETRND from $F37D: the same RR; A = L = $12 there, on all three references
bb_setrnd:
                push    de
                call    setrnd_body
                pop     ix                  ; the FCB
                ld      a, (ix+14)
                rrca
                and     $80
                ld      h, a                ; H = RS's low bit, at bit 7 (RS 1: HL = $8012)
                ; Evidence: evidence/setrnd_run2.out.
                ld      a, $12              ; A = L = $12
                ld      l, a
                ret
; cc_chk -- INNOE ($08) and CONIN ($01) take a Ctrl-C as BUFIN does, on the CF-3300 under MSX-DOS and through
; $F37D from BASIC alike: `^C` and the warm boot, or BASIC's prompt without an echo (cc_break's two arms below).
; Any other key goes back to the caller. DIRIN ($07) returns a Ctrl-C as a key.
; Evidence: evidence/AE_dosctlc_fns.out, evidence/AE_basctlc_fns.out.
cc_chk:
                call    con_sw
                jp      z, innoe_body       ; Ctrl-P / Ctrl-N: the echo switched, the next key
                                            ; (disk/kernel-console.asm)
; cc_chk's end (disk/runtime.asm): a Ctrl-C breaks, any other key goes back.
cc_brk:
                cp      $03
                ret     nz
                jp      cc_break
hk_dsko:
                call    hkd_dse             ; DE = the sector, C = the drive, HL at the statement's end
                push    hl
                scf                         ; a write
                call    dsk_phyd
                pop     hl
                jr      stmt_ret

