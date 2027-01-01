; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
; CLEAN-ROOM: own code, from black-box measurements: evidence/mclread_probe.out (how the references read 370 strings) and
; evidence/vcbstate_probe.out (what they leave in the published cells, also while PLAY waits). No disassembly.
;
; mcl.asm -- DRAW and PLAY: one reader for the strings of both, and their commands. The parts stand in gaps between the fixed
; entries: the file is included once for each, with MCL_PART its number.
;
; The published cells: MCLTAB, the commands of the statement that runs; MCLFLG, 0 for DRAW and $FF for PLAY; MCLLEN and MCLPTR, what is
; left of the string. X keeps the string it leaves on the stack: MCLPTR, then MCLLEN with a 1 below it; a word 0 ends them.

    IF MCL_PART = 1
; A command table: the letter, the value without a number (0: the command reads what follows itself), the routine. 0 ends it.
; A routine gets the letter in C and the number in DE; C-flag: there was none, DE is the table's value.
dr_table:
                db      'M',0
                dw      dr_m
                db      'B',0
                dw      dr_b
                db      'N',0
                dw      dr_n
                db      'A',255
                dw      dr_a
                db      'C',255
                dw      dr_c
                db      'S',255
                dw      dr_s
                db      'X',0
                dw      mcl_x
                db      0,0                 ; any other character: a direction, or an error
                dw      dr_dir
    ENDIF

    IF MCL_PART = 2
pl_table:
                db      'R',4
                dw      pl_rest
                db      'N',255
                dw      pl_n
                db      'O',4
                dw      pl_o
                db      'L',4
                dw      pl_l
                db      'T',120
                dw      pl_t
                db      'V',8
                dw      pl_v
                db      'S',1
                dw      pl_s
                db      'M',255
                dw      pl_m
                db      'X',0
                dw      mcl_x
                db      0,0                 ; any other character: a note, or an error
                dw      pl_note
    ENDIF

    IF MCL_PART = 3
; ===========================================================================
; The reader
; ===========================================================================
; mcl_next runs the commands of the string in MCLLEN / MCLPTR. It returns to what is below the word 0 on the stack.
mcl_next:
                ld      a,(MCLFLG)
                or      a
                jr      z,mcl_fetch
                call    pl_room
                jp      c,pl_wait
mcl_fetch:
                call    mcl_getc
                jp      z,mcl_pop
                ld      c,a
                ld      hl,(MCLTAB)
mcl_find:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,mcl_found
                cp      c
                jr      z,mcl_found
                inc     hl
                inc     hl
                inc     hl
                jr      mcl_find
mcl_found:
                ld      a,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ld      hl,mcl_next
                push    hl
                push    de                  ; the `ret`s below go to the command
                or      a
                ret     z
                ld      e,a
                jp      mcl_number
    ENDIF

    IF MCL_PART = 4
mcl_number:                                 ; a routine calls it with its own value in E
                ld      d,0
                call    mcl_getc
                scf
                ret     z
                cp      'A'
                jr      c,mcl_given
                cp      'Z'+1
                jr      nc,mcl_given
                call    mcl_unget
                scf
                ret
mcl_given:
                call    mcl_val
                or      a
                ret
    ENDIF

    IF MCL_PART = 5
; The end of a string: back to the one that X left.
mcl_pop:
                pop     bc
                ld      a,c
                or      a
                ret     z
                pop     hl
                ld      (MCLPTR),hl
                ld      a,b
                ld      (MCLLEN),a
                jp      mcl_next
    ENDIF

    IF MCL_PART = 6
; X<string variable>;
mcl_x:
                call    mcl_name
                pop     de                  ; mcl_next
                ld      de,(MCLPTR)
                push    de
                ld      a,(MCLLEN)
                ld      b,a
                ld      c,1
                push    bc
                push    ix
                call    stk_guard           ; Out of memory, if X goes too deep
                call    mcl_string
                pop     ix
                jp      mcl_next
    ENDIF

    IF MCL_PART = 7
; MCLLEN / MCLPTR := the string that the text HL gives. HL = behind it. Clobbers the rest.
mcl_string:
                call    str_eval
                push    hl
                call    fn_str
                ld      de,MCLLEN
                ld      bc,3
                ldir
                pop     hl
                ret
    ENDIF

    IF MCL_PART = 8
; The number that starts with A: signs, then digits or = and a variable, with a ; that belongs to it. DE = the number.
mcl_val:
                cp      '='
                jp      z,mcl_var
                cp      '-'
                jr      z,mcl_minus
                cp      '+'
                jp      nz,mcl_digits
                call    mcl_need
                jr      mcl_val
mcl_minus:
                call    mcl_need
                call    mcl_val
                jp      neg_de
    ENDIF

    IF MCL_PART = 9
; Digits only. Keeps BC.
mcl_digits:
                ld      de,0
mcl_digit:
                cp      ';'
                ret     z
                sub     '0'
                jp      c,mcl_unget
                cp      10
                jp      nc,mcl_unget
                call    de_x10
                jp      c,err_illegal        ; 65535 at most
                call    mcl_getc
                jr      nz,mcl_digit
                ret
    ENDIF

    IF MCL_PART = 10
mcl_var:
                call    mcl_name
                push    ix
                call    eval_int16_checked
                pop     ix
                ret
    ENDIF

    IF MCL_PART = 11
; A variable's name up to the ;, for main's evaluator. HL = the text.
mcl_name:
                ld      hl,GFX_DEXP
                ld      b,MCL_NAME_MAX
                call    mcl_need
                cp      'A'
                jr      c,mcl_bad
mcl_nm_char:
                ld      (hl),a
                cp      ';'
                jr      z,mcl_nm_end
                inc     hl
                call    mcl_need
                djnz    mcl_nm_char
mcl_bad:
                jp      err_illegal
mcl_nm_end:
                inc     hl
                ld      (hl),0
                ld      hl,GFX_DEXP
                ret
    ENDIF

    IF MCL_PART = 12
; A = the next character, in upper case, blanks skipped. Z: the string is at its end. mcl_need: that is an error.
; They keep the other registers.
mcl_need:
                call    mcl_getc
                ret     nz
                jp      mcl_bad
mcl_getc:
                push    hl
mcl_gc_next:
                ld      hl,MCLLEN
                ld      a,(hl)
                or      a
                jr      z,mcl_gc_end
                dec     (hl)
                ld      hl,(MCLPTR)
                ld      a,(hl)
                inc     hl
                ld      (MCLPTR),hl
                cp      ' '
                jr      z,mcl_gc_next
                call    upcase
                cp      'a'                 ; (never) NZ
mcl_gc_end:
                pop     hl
                ret
    ENDIF

    IF MCL_PART = 13
mcl_unget:
                push    hl
                ld      hl,MCLLEN
                inc     (hl)
                ld      hl,(MCLPTR)
                dec     hl
                ld      (MCLPTR),hl
                pop     hl
                ret
    ENDIF

    IF MCL_PART = 14
; A = the number DE, if it is B to C; else Illegal function call.
mcl_range:
                ld      a,c
                cp      e
                ld      a,0
                sbc     a,d
                jr      c,mrg_bad
                ld      a,e
                cp      b
                ret     nc
mrg_bad:
                jp      err_illegal
    ENDIF

    IF MCL_PART = 15
; ===========================================================================
; DRAW <string>. The published cells: GRPACX, GRPACY, the last point; DRWFLG, bit 7 after B and bit 6 after N; DRWSCL, S's number;
; DRWANG, A's. DRAW plots in ATRBYT, the colour of the last drawing statement.
; ===========================================================================
ex_draw:
                call    gfx_mode_gate
                call    mcl_string
                push    hl
                ld      hl,dr_table
                ld      (MCLTAB),hl
                xor     a
                ld      (MCLFLG),a
                ld      (DRWFLG),a
                ld      hl,pop_exec
                push    hl
                ld      hl,0
                push    hl
                jp      mcl_next
    ENDIF

    IF MCL_PART = 16
dr_b:
                ld      a,$80
                jr      dr_flag
dr_n:
                ld      a,$40
dr_flag:
                ld      hl,DRWFLG
                or      (hl)
                ld      (hl),a
                ret
    ENDIF

    IF MCL_PART = 17
dr_a:                                           ; A256 is A0, as on the references
                ld      a,e
                cp      4
                jp      nc,mcl_bad
                ld      (DRWANG),a
                ret
    ENDIF

    IF MCL_PART = 18
dr_s:
                jp      c,mcl_bad
                ld      bc,$00FF
                call    mcl_range
                ld      (DRWSCL),a
                ret
    ENDIF

    IF MCL_PART = 19
dr_c:                                           ; C257 is C1, as on the references
                jp      c,mcl_bad
                ld      a,e
                call    MCL_SETATR
                ret     nc
                jp      mcl_bad
    ENDIF

    IF MCL_PART = 20
; The eight directions: up and up-left, and so many quarter turns, which come on top of A's. A quarter is (x,y) -> (y,-x).
; A letter's place in the text, from its end: the turns, and 4 for U's four.
dr_dirs:        db      "RDLUEFGH"
dr_dir:
                ld      a,c
                ld      hl,dr_dirs
                ld      bc,8
                cpir
                jp      nz,mcl_bad
                push    bc
                ld      e,1
                call    mcl_number
                call    dr_scale
                call    neg_de
                pop     bc
                ld      h,d
                ld      l,e
                bit     2,c
                jp      z,dr_step
                ld      hl,0
                jp      dr_step
    ENDIF

    IF MCL_PART = 21
; A step from the last point: HL in x, DE in y, turned C times and by A's angle.
dr_step:
                ld      a,(DRWANG)
                add     a,c
                and     3
                ld      b,a
                inc     b
                jr      dr_turned
dr_turn:
                ex      de,hl
                call    neg_de
dr_turned:
                djnz    dr_turn
                ld      b,h
                ld      c,l
                call    gr_from_last
                jp      dr_to
    ENDIF

    IF MCL_PART = 22
; To the point (BC,DE): a line, but not after B; it becomes the last point, but not after N.
dr_to:
                ld      hl,DRWFLG
                ld      a,(hl)
                ld      (hl),0
                add     a,a
                push    af
                push    bc
                push    de
                call    nc,dr_line
                jp      dr_to_at
    ENDIF

    IF MCL_PART = 23
dr_to_at:
                pop     de
                pop     bc
                pop     af
                ret     m                   ; with N the position stays
                jp      crd_ac
    ENDIF

    IF MCL_PART = 24
; M x,y to a point; M with a sign in front of x: a step.
dr_m:
                call    mcl_need
                cp      '+'
                jr      z,dr_m_x
                cp      '-'
dr_m_x:
                push    af
                call    mcl_val
                push    de
                call    mcl_need
                cp      ','
                jp      nz,mcl_bad
                call    mcl_need
                call    mcl_val
                pop     bc
                pop     af
                jp      nz,dr_to
                push    bc
                call    dr_scale
                pop     hl
                push    de
                ex      de,hl
                call    dr_scale
                pop     hl
                ex      de,hl
                ld      c,0
                jp      dr_step
    ENDIF

    IF MCL_PART = 25
; DE := DE * S / 4, cut off towards 0; as it is as long as S is 0. The product is a word: $8000 counts as positive.
; Evidence: docs/spec-basic-lineerr.md, section 12.
dr_scale:
                ld      a,(DRWSCL)
                or      a
                ret     z
                ld      hl,0
                ld      b,a
dr_sc_add:
                add     hl,de
                djnz    dr_sc_add
    IF NOT DEFINED MSX2_BASIC
                jp      dr_sc_quarter
    ENDIF
    ENDIF

    IF MCL_PART = 53
dr_sc_quarter:
                ex      de,hl
                ld      b,d
                bit     7,d
                call    nz,neg_de
                ld      a,b
                xor     d
                push    af
                srl     d
                rr      e
                srl     d
                rr      e
                pop     af
                ret     p                   ; it was positive, or $8000
                jp      neg_de
    ENDIF

    IF MCL_PART = 26
; ===========================================================================
; PLAY <string>[,<string>[,<string>]].
;
; A voice block (37 bytes, the number in VOICEN and QUEUEN): 2 the rest of the string, its length and address, 0 when the voice is
; at its end; 7 the length of the last packet and 8 the packet; 15 octave, 16 length, 17 tempo; 18 the volume, or bit 4 and the shape,
; and bit 6 after a new M; 19 M.
; The voices take turns: one goes on until its queue has less than PL_ROOM bytes free, then the next one. As on the references, a voice
; that waits inside X's string does not return to the string around it. PRSCNT: how many voices are at their end, one without a string
; at once, and bit 7 after the first round, which starts the music.
; ===========================================================================
ex_play:
                call    H_PLAY
                ei                          ; a cartridge comes here through CALBAS, which leaves them off; PLAY waits for its queues
                xor     a
                ld      (VCBA+PLV_LEN),a
                ld      (VCBB+PLV_LEN),a
                ld      (VCBC+PLV_LEN),a
                ld      (VOICEN),a
pl_arg:
                call    req_operand
                cp      ','
                jp      z,err_syntax
                call    mcl_string
                push    hl
                call    pl_keep
                pop     hl
                call    skip_comma
                jp      nz,pl_go
                ld      a,(VOICEN)
                inc     a
                ld      (VOICEN),a
                cp      3
                jr      nz,pl_arg
                jp      err_syntax
    ENDIF

    IF MCL_PART = 27
pl_go:
                call    stmt_must_end
                push    hl
                ld      (SAVSP),sp
                ld      hl,pl_table
                ld      (MCLTAB),hl
                xor     a
                ld      (PRSCNT),a
                dec     a
                ld      (MCLFLG),a
                ld      a,(VOICEN)          ; the voices without a string are at their end, before the first note
pl_absent:
                inc     a
                cp      3
                jp      z,pl_round
                push    af
                call    pl_mark
                pop     af
                jr      pl_absent
                jp      pl_round
    ENDIF

    IF MCL_PART = 28
pl_round:
                xor     a
pl_voice:
                ld      (VOICEN),a
                ld      (QUEUEN),a
    IF $ < $0200
                jr      pl_try
                ds      $016B - $
; On an MSX2 this address is BIGFIL. The game "1942" calls it on an MSX1 as well,
; where the real machine comes back without harm.
                ret
pl_try:
                call    pl_room
                jr      pl_tried
                ds      $0171 - $
; NSETWR on an MSX2; a few demos call it on an MSX1 too, and it does no harm there.
                ret
pl_tried:
    ELSE
                call    pl_room
    ENDIF
                jp      c,pl_next
                call    pl_string
                ld      a,(hl)
                or      a
                jp      z,pl_next
                ldir
                push    hl
                pop     ix
                ld      hl,pl_end
                push    hl
                ld      h,b             ; 0 after LDIR
                ld      l,b
                push    hl
                jp      mcl_fetch
    ENDIF

    IF MCL_PART = 29
; No room after a command. At the end of its string the voice is done, as the end marker needs no more than a byte; else it waits.
pl_wait:
                call    mcl_getc
                push    af
                call    nz,mcl_unget
                pop     af
                call    z,pl_done_mark
                ld      hl,4*PL_X_KEPT + 4
                add     hl,sp
                ld      de,(SAVSP)
                or      a
                sbc     hl,de
                jp      c,err_illegal
                ld      sp,(SAVSP)
                jp      pl_leave
    ENDIF

    IF MCL_PART = 30
; The voice's string is at its end.
pl_end:
                call    pl_done_mark
pl_leave:
                call    pl_save
pl_next:
                ld      a,(VOICEN)
                inc     a
                cp      3
                jp      nz,pl_voice
                ld      hl,PRSCNT
                bit     7,(hl)
                set     7,(hl)
                jp      nz,pl_started
                ld      hl,PLYCNT
                inc     (hl)
                call    MCL_STRTMS
                jp      pl_started
    ENDIF

    IF MCL_PART = 31
pl_started:
                ld      a,(PRSCNT)
                cp      $83
                jr      z,pl_done
                call    MCL_BREAKX
                jp      nc,pl_round
                call    MCL_GICINI          ; CTRL-STOP: the music is over, and then the break behind the statement, or the STOP trap
                ld      a,3                 ; Evidence: evidence/brkcont_probe.out
                ld      (INTFLG),a
                pop     hl
                jp      iscntc
pl_done:
                pop     hl
                ret
pl_one_blank:       db      ' '
    ENDIF

    IF MCL_PART = 32
; C: the voice's queue has less than PL_ROOM bytes free. Clobbers all.
pl_room:
                ld      a,(QUEUEN)
                call    MCL_LFTQ
                cp      PL_ROOM
                ret
    ENDIF

    IF MCL_PART = 33
; The end marker, for the voice's queue or for queue A.
pl_done_mark:
                ld      a,(QUEUEN)
pl_mark:
                ld      e,$FF
                call    MCL_PUTQ
                ld      hl,PRSCNT
                inc     (hl)
                ret
    ENDIF

    IF MCL_PART = 34
; The voice's block := MCLLEN / MCLPTR, for a voice that is not at its end: an empty string becomes a blank. Clobbers AF, BC, DE, HL.
pl_keep:
                ld      hl,MCLLEN
                ld      a,(hl)
                or      a
                jr      nz,pl_save
                inc     (hl)
                ld      hl,pl_one_blank
                ld      (MCLPTR),hl
pl_save:
                call    pl_string
                ex      de,hl
                ldir
                ret
    ENDIF

    IF MCL_PART = 35
; HL = where the voice's block keeps the rest of its string, DE = MCLLEN, BC = its size.
pl_string:
                ld      l,PLV_LEN
                call    MCL_GETVC2
                ld      de,MCLLEN
                ld      bc,3
                ret
    ENDIF

    IF MCL_PART = 36
pl_o:
                ld      bc,$0108
                call    mcl_range
                ld      (ix+PLV_OCT-PLV_IX),a
                ret
    ENDIF

    IF MCL_PART = 37
pl_l:
                ld      bc,$0140
                call    mcl_range
                ld      (ix+PLV_NOTEL-PLV_IX),a
                ret
    ENDIF

    IF MCL_PART = 38
pl_t:
                ld      bc,$20FF
                call    mcl_range
                ld      (ix+PLV_TEMPO-PLV_IX),a
                ret
    ENDIF

    IF MCL_PART = 39
pl_s:
                call    pl_v
                set     4,(ix+PLV_VOL-PLV_IX)
                ret
    ENDIF

    IF MCL_PART = 40
pl_v:
                ld      bc,$000F
                call    mcl_range
                ld      c,a
                ld      a,(ix+PLV_VOL-PLV_IX)
                and     $40
                or      c
                ld      (ix+PLV_VOL-PLV_IX),a
                ret
    ENDIF

    IF MCL_PART = 41
pl_m:
                ld      a,d
                or      e
                jr      z,pl_bad
                ld      l,(ix+PLV_ENV-PLV_IX)
                ld      h,(ix+PLV_ENV+1-PLV_IX)
                sbc     hl,de               ; (no carry)
                ret     z                   ; the same: the next note does not carry it
                ld      (ix+PLV_ENV-PLV_IX),e
                ld      (ix+PLV_ENV+1-PLV_IX),d
                set     6,(ix+PLV_VOL-PLV_IX)
                ret
pl_bad:
                jp      err_illegal
    ENDIF

    IF MCL_PART = 42
; A to G [#|+|-] [length] [.]. A sharp or flat stays in the octave. The length: digits only, 0 for L's.
pl_note:
                ld      a,c
                sub     'A'
                cp      7
                jp      nc,pl_bad
                ld      c,a
                ld      b,0
                ld      hl,pl_semis
                add     hl,bc
                ld      b,(hl)
                ld      c,(ix+PLV_OCT-PLV_IX)
                dec     c
                call    mcl_getc
                jr      z,pl_n_plain
                cp      '#'
                jr      z,pl_n_sharp
                cp      '+'
                jr      z,pl_n_sharp
                cp      '-'
                jr      nz,pl_n_length
                dec     b
                dec     b
pl_n_sharp:
                inc     b
pl_n_behind:                                ; B = the note, C = the octave: what follows a note
                call    mcl_getc
                jr      nz,pl_n_length
pl_n_plain:
                ld      a,';'               ; no length: 0
pl_n_length:
                call    mcl_digits
                ld      a,c
                jp      pl_tone
    ENDIF

    IF MCL_PART = 43
; The note B, 1 to 12, with 0 and 13 the same as 12 and 1, A octaves up, with the length DE.
pl_tone:
                push    de
                ld      e,b
                ld      d,0
                ld      hl,pl_tones
                add     hl,de
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                or      a
                jr      z,pl_t_found
pl_t_octave:
                srl     d
                rr      e
                dec     a
                jr      nz,pl_t_octave
pl_t_found:
                ld      hl,0
                adc     hl,de               ; rounded
                pop     de
                push    hl
                call    pl_ticks
                pop     de
                ld      a,(ix+PLV_VOL-PLV_IX)
                res     6,(ix+PLV_VOL-PLV_IX)
                or      $80
                jp      pl_packet
    ENDIF

    IF MCL_PART = 44
; N: a note by its number, and behind the `;` a length, as behind a letter; 0 a rest of the shortest length.
; Evidence: evidence/playnlen_measure.out.
pl_n:
                ld      bc,$0060
                call    mcl_range
                ld      hl,0
                or      a
                jp      z,pl_n_rest
                ld      c,$FF
pl_n_octave:
                inc     c
                sub     12
                jr      nc,pl_n_octave
                add     a,13
                ld      b,a
                jp      pl_n_behind
    ENDIF

    IF MCL_PART = 45
pl_rest:
                ld      a,d
                or      e
                jp      z,pl_bad
                call    pl_ticks
                jr      pl_r_go
pl_n_rest:
                call    pl_dots
pl_r_go:
                ld      de,0
                ld      a,$80
                jp      pl_packet
    ENDIF

    IF MCL_PART = 46
; A packet: HL = the ticks, A = the volume byte, DE = the tone, 0 for a rest.
; [bytes behind the first two * 32 + ticks, high] [ticks, low] [volume] ([M, high] [low]) ([tone, high] [low])
pl_packet:
                push    de
                ex      de,hl
                call    pl_p_start
                ld      (hl),d
                inc     hl
                ld      (hl),e
                inc     hl
                ld      (hl),a
                inc     hl
                pop     de
                ld      b,$20
                bit     6,a
                jr      z,pl_p_tone
                ld      a,(ix+PLV_ENV+1-PLV_IX)
                ld      (hl),a
                inc     hl
                ld      a,(ix+PLV_ENV-PLV_IX)
                ld      (hl),a
                inc     hl
                ld      b,$60
pl_p_tone:
                ld      a,d
                or      e
                jp      z,pl_p_send
                ld      (hl),d
                inc     hl
                ld      (hl),e
                ld      a,b
                add     a,$40
                ld      b,a
                jp      pl_p_send
    ENDIF

    IF MCL_PART = 47
pl_p_send:
                call    pl_p_start
                ld      a,(hl)
                or      b
                ld      (hl),a
                ld      a,b
                rlca
                rlca
                rlca
                add     a,2
                ld      (ix+PLV_PACKLEN-PLV_IX),a
                ld      b,a
                di                          ; the player sees whole packets only
pl_p_byte:
                push    bc
                push    hl
                ld      e,(hl)
                ld      a,(QUEUEN)
                call    MCL_PUTQ
                pop     hl
                pop     bc
                inc     hl
                djnz    pl_p_byte
                ei
                ret
    ENDIF

    IF MCL_PART = 48
pl_p_start:
                push    ix
                pop     hl
                inc     hl
                inc     hl
                inc     hl
                ret
    ENDIF

    IF MCL_PART = 49
; The ticks of a whole note at T1: a machine with 60 frames a second counts more of them for the same time (evidence/playrate60.out).
    IF LOCALE_INT = LOCAL_INT_60HZ
PL_WHOLE        equ     14400
    ELSE
PL_WHOLE        equ     12000
    ENDIF

; HL = the ticks of the length DE, 0 for L's: PL_WHOLE / (T * length), and the dots behind it.
; A length makes VALTYP an integer: a USR routine that played a note gives a number.
pl_ticks:
                ld      bc,$0040
                call    mcl_range
                or      a
                jr      nz,pl_tk_given
                ld      a,(ix+PLV_NOTEL-PLV_IX)
pl_tk_given:
                ld      l,a
                call    set_factyp2
                ld      h,0
                ld      d,h
                ld      e,(ix+PLV_TEMPO-PLV_IX)
                call    mul16x16_32
                ld      b,h
                ld      c,l
                ld      de,PL_WHOLE
                call    udiv16
                ex      de,hl
                jp      pl_dots
    ENDIF

    IF MCL_PART = 50
; Each dot adds half of what the one before it added, rounded. At least 5 ticks.
pl_dots:
                ld      d,h
                ld      e,l
pl_d_next:
                call    mcl_getc
                jr      z,pl_d_end
                cp      '.'
                jr      nz,pl_d_other
                srl     d
                rr      e
                adc     hl,de
                jr      pl_d_next
pl_d_other:
                call    mcl_unget
pl_d_end:
                ld      a,h
                or      a
                ret     nz
                ld      a,l
                cp      5
                ret     nc
                ld      l,5
                ret
    ENDIF

    IF MCL_PART = 51
pl_semis:       db      10,12,1,3,5,6,8     ; A to G
    ENDIF

    IF MCL_PART = 52
; The tones of octave 1, C to B, with the B in front and the C behind for a flat C and a sharp B. An octave up is half of it, rounded.
pl_tones:       dw      $0714,$0D5D,$0C9C,$0BE7,$0B3C,$0A9B,$0A02,$0973,$08EB,$086B,$07F2,$0780,$0714,$0D5D
    ENDIF
