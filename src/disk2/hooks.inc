; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; hooks.inc -- the hooks Disk BASIC takes, all published, in the order of the jumps in basic.asm. The start (rom.asm) fills them in.
        dw 0FE12h               ; DSKF
        dw 0FE17h               ; DSKI
        dw 0FDEFh               ; DSKO
        dw 0FDF9h               ; NAME
        dw 0FDFEh               ; KILL
        dw 0FE08h               ; COPY
        dw 0FE7Bh               ; FILE
        dw 0FE21h               ; LSET
        dw 0FE26h               ; RSET
        dw 0FE2Bh               ; FIEL
        dw 0FE30h               ; MKI
        dw 0FE35h               ; MKS
        dw 0FE3Ah               ; MKD
        dw 0FE3Fh               ; CVI
        dw 0FE44h               ; CVS
        dw 0FE49h               ; CVD
        dw 0FE4Eh               ; GETP
        dw 0FE58h               ; NOFO
        dw 0FE5Dh               ; NULO
        dw 0FE62h               ; NTFL
        dw 0FE71h               ; BINS
        dw 0FE76h               ; BINL
        dw 0FE80h               ; DGET
        dw 0FE85h               ; FILO
        dw 0FE8Ah               ; INDS
        dw 0FE99h               ; LOC
        dw 0FE9Eh               ; LOF
        dw 0FEA3h               ; EOF
        dw 0FEADh               ; BAKU
        dw 0FEB2h               ; PARD
        dw 0FEB7h               ; NODE
        dw 0FEFDh               ; ERRP
        dw 0FFACh               ; FORM
        dw 0FFA7h               ; PHYD
