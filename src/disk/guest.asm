; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; Part of zerobas-disk, included by disk.asm in layout order (build with `pasmo -I disk`).
; This ROM behind another disk ROM, which came first in the ROM scan and has the file system: a kernel of MSX-DOS 2, or
; another maker's disk ROM of MSX-DOS 1. Here only the floppy driver runs, its entries $4010 - $401F and the motor's
; timer. disk/docs/overview/boot-and-init.md, "As the second disk ROM".
; CLEAN-ROOM: MSX2 TH and MSX-DOS 2 published cells; what a disk ROM claims beside another one, black box
; (evidence/dos2k_slave_hbf700p_220.out, evidence/dos2k_slave_nms8250_220.out).

; The RAM of a later disk ROM, taken below HIMEM: a parameter block for each of two drives, and at the top, where SLTWRK
; points, the cells $F1BF - $F1C8. The first disk ROM has cells of its own at these addresses, so g_x exchanges them for
; the time this ROM works. Behind a kernel of MSX-DOS 2, HIMEM is $F1C9 and they are $F1BF - $F1C8 themselves; so they are
; when a kernel in a later slot took over from this ROM. A transfer's own state, the seven cells from FDC_IFF on and
; DSK_MEDIA with P1_DEST, means nothing between two calls: the first ROM's ten bytes there wait on the stack (g_ten).
G_DPBS          equ     2 * 21              ; NOT-A-CELL
G_CELLS         equ     DRV_NUM + 1 - MOTOR_CNT ; NOT-A-CELL
G_FDC           equ     FDC_TRY + 1 - FDC_IFF ; NOT-A-CELL
G_TEN           equ     G_FDC + 3           ; NOT-A-CELL
G_SIZE          equ     G_DPBS + G_CELLS    ; NOT-A-CELL
; g_init -- INIT behind another disk ROM: the RAM, our drives behind those already in DRVTBL and DPBLIST, and H.TIMI for
; the motor. One drive counts as two letters unless $F33F is 0, which the first disk ROM leaves with CTRL held at power-on.
; Evidence: evidence/fardrive_calls.out, evidence/dos2k_slave_which.out.
;   in: the INIT's AF on the stack (A = our slot byte)
g_init:
                ld      hl, (HIMEM)
                ld      de, -G_CELLS
                add     hl, de
                push    hl
                ld      de, G_CELLS - G_SIZE
                add     hl, de
                call    lr_stk              ; HIMEM, the stack and MS-BASIC's layout below it
                pop     de
                pop     af                  ; our slot
                push    af
                call    sw_put
                di
                call    g_x
                call    drv_find
                ld      (MOTOR_CNT), hl     ; := 0 (drv_find leaves HL so), and DSKCHG_CNT: the first DSKCHG says unknown
                ld      a, (DRV_NUM)
                ld      hl, DSK_CURDRV
                dec     a
                or      (hl)
                cp      1                   ; Cy: one drive, and it doesn't count as two
                sbc     a, a
                add     a, 2
                pop     de                  ; D = our slot
                push    de
                ld      e, a
                push    de
                call    g_x
                xor     a
                call    ent_of              ; the first free entry: HL; C = the drives before
                pop     de
                call    st_de               ; the drives, our slot
                ld      b, 0
                ld      hl, DPBLIST
                add     hl, bc
                add     hl, bc
                ld      de, (HIMEM)
                call    gin_dpb
                call    gin_dpb
                ld      hl, DEVICE
                ld      a, (hl)
                inc     (hl)
                ld      e, a
                add     a, a
                add     a, e
                add     a, low DRVINT
                ld      e, a
                ld      d, high DRVINT      ; DRVINT's entry DEVICE: what was in H.TIMI. A DOS 2 kernel moves the entries
                call    timi_to             ; one down when the ROM scan is over: ms_timi goes by DRVTBL
                ld      hl, H_TIMI
                ld      de, ms_timi
                pop     af                  ; our slot
                call    hook_a
                ei
                ret
; gin_dpb -- DPBLIST's word at HL := DE, a DPB there for drive C, a 720 KB disk's as on the references: a kernel sizes
; its sector buffer by them. HL, DE and C past it.
gin_dpb:
                call    st_de_inc
                push    hl
                ex      de, hl
                ld      (hl), c
                push    bc
                ld      b, $F9
                call    gdp_ext             ; DE = the byte behind the DPB
                pop     bc
                inc     de
                inc     de
                inc     c
                pop     hl
                ret
; g_sel -- unit A in the mechanism, with the prompt when the other one was. The cells of the first disk ROM are
; exchanged for ours, interrupts off, and the caller returns through g_sel's second half, which undoes both. Every register kept, IY
; only at the end; the shadow set is clobbered, as CALSLT does. During the prompt IX and IY are the caller's: the prompt
; of MSX-DOS 2.20 needs them. Evidence: evidence/dos2k_second_hbf700p.out.
g_sel:
                push    iy                  ; behind the return address
                ex      af, af'
                call    di_get              ; P/V: interrupts were on
                push    af
                push    af                  ; G_TEN bytes for g_ten
                push    af
                push    af
                push    af
                push    af
                ex      af, af'
                push    af
                push    bc
                push    de
                push    hl
                push    af
                call    g_x
                pop     af
                ld      hl, G_DRV
                cp      (hl)
                ld      (hl), a
                jr      z, gsl_go
                call    drv_sw
                jr      nz, gsl_go          ; two drives: no prompt
                push    af
                call    g_x
                call    own_ent             ; C = the drives before ours
                pop     af
                add     a, c
                call    g_prm
                di
                call    g_x
gsl_go:
                ld      hl, 8 + G_TEN + 4   ; past the four registers, the ten bytes, the flags and IY
                add     hl, sp
                call    hl_at
                push    hl
                pop     iy                  ; IY = the return address
                pop     hl
                pop     de
                pop     bc
                pop     af
                call    g_ten
                exx
                ex      af, af'
                call    jp_iy               ; the caller, up to its RET
; and what g_sel did is undone
                call    g_ten
                ld      sp, hl
                call    g_x
                pop     af
                jp      po, gbk_di
                ei
gbk_di:
                pop     iy
                pop     hl                  ; the return address, used already
                exx
                ex      af, af'
                ret
; g_ten -- the shadow registers, then a transfer's ten cells and the G_TEN bytes behind the return address change
; places. HL past those. Clobbers AF, BC, DE of the shadow set.
g_ten:
                ex      af, af'
                exx
                ld      hl, 2
                add     hl, sp
                ld      de, FDC_IFF
                ld      b, G_FDC
                call    gx_lp
                ld      de, DSK_MEDIA       ; and P1_DEST behind it
                ld      b, G_TEN - G_FDC
                jr      gx_lp
; g_x -- the driver's cells and our RAM's copy of them change places. Clobbers AF, BC, DE, HL.
g_x:
                call    g_adr
                ld      de, MOTOR_CNT
                ld      b, G_CELLS
gx_lp:
                ld      a, (de)
                ld      c, (hl)
                ld      (hl), a
                ld      a, c
                ld      (de), a
                inc     hl
                inc     de
                djnz    gx_lp
                ret
; own_ent -- our entry in DRVTBL: HL = it, DE = DRVINT's, C = the drives before ours. ent_of: the entry of slot A, 0 the
; first free one. Not there: DE = zeroes. Clobbers AF, B.
own_ent:
                call    k402d_body
ent_of:
                ld      b, a
                ld      c, 0
                ld      hl, DRVTBL_S
                ld      de, DRVINT
eof_lp:
                ld      a, b
                inc     l
                cp      (hl)
                dec     hl                  ; (no flags)
                ret     z
                ld      a, c
                add     a, (hl)
                ld      c, a
                inc     l
                inc     l
                inc     e
                inc     e
                inc     e
                ld      a, l
                cp      low DRVINT
                jr      nz, eof_lp
                ld      de, $400A           ; the ROM header's zeroes
                ret
