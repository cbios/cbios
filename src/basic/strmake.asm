; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; strmake.asm -- making a string: the space for it, its temporary, its bytes.
;
; CLEAN-ROOM: own design, on the published cells: FRETOP (the last free byte: the string
; space is used downward from there), STKTOP (its floor, the byte below the space) and the
; temporaries at TEMPPT. Checked black-box against the VG-8020 by
; probes/basic/basic_probe_strpeak.py and basic_probe_strtop.py.
;
; Every operation makes one new string from its operands where they are; then the operands
; leave the temporaries, the newer first, and the result goes on. A full string space
; is collected first (basic/strspace.asm). A descriptor stays put during that, a body does
; not: a body's address is read after str_room, never before.
; What is made of other strings is in basic/strjoin.asm, copying and storing in basic/strstore.asm.

