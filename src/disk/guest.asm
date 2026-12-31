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
; when a kernel in a later slot took over from this ROM. A transfer's own state is on the stack.
G_DPBS          equ     2 * 21              ; NOT-A-CELL
G_CELLS         equ     DRV_NUM + 1 - MOTOR_CNT ; NOT-A-CELL
G_SIZE          equ     G_DPBS + G_CELLS    ; NOT-A-CELL
