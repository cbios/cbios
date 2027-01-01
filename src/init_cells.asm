; The system area from LINL40 to ASPCT2 at the start; chkram_done (main.asm) copies it.
init_cells:
        IF LOCALE_BASIC = LOCAL_BASIC_JP
                db      39              ; LINL40
        ELSE
                db      37
        ENDIF
                db      29,32           ; LINL32, LINLEN
                db      24,14           ; CRTCNT, CLMLST
                dw      $0000,$0000,$0800,$0000,$0000   ; screen 0: TXTNAM, TXTCOL, TXTCGP, TXTATR, TXTPAT
                dw      $1800,$2000,$0000,$1B00,$3800   ; screen 1: T32NAM and on
                dw      $1800,$2000,$0000,$1B00,$3800   ; screen 2: GRPNAM and on
                dw      $0800,$0000,$0000,$1B00,$3800   ; screen 3: MLTNAM and on
                db      1               ; CLIKSW
                db      1,1             ; CSRY, CSRX
                db      0               ; CNSDFG
                db      0,$A0,0,0,0,0,0,0               ; RG0SAV-RG7SAV
                db      0,0             ; STATFL, TRGFLG
                db      COLOR_FORE,COLOR_BACK,COLOR_BORDER
                db      0,0,0,0,0,0     ; MAXUPD, MINUPD
                db      COLOR_FORE      ; ATRBYT
                dw      QUETAB          ; QUEUES: queues 0-2 are set up by GICINI, through INITIO
                db      $FF             ; FRCNEW
                db      1,0             ; SCNCNT: the keyboard is read at the first interrupt; REPCNT
                dw      KEYBUF,KEYBUF   ; PUTPNT, GETPNT
                db      83,92,38,45,15  ; the tape: CS120 (1200 baud)
                db      37,45,14,22,31  ; CS240 (2400 baud)
                db      83,92,38,45,15  ; the current speed, LOW_, HIGH_ and HEADER: 1200 baud
        IF VDP = TMS99X8
                dw      $0100,$0100     ; ASPCT1, ASPCT2, for GTASPC. On MSX2 CHGMOD sets them.
        ENDIF
init_cells_end:
