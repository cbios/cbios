; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; graphics.asm -- the graphics statements and functions in the main ROM: PSET, PRESET, POINT, SPRITE (statement and function), PUT
; SPRITE, VDP(n) and BASE(n) with their assignments, and PAINT's arguments. LINE, CIRCLE and PAINT are in files
; of their own, DRAW in basic/mcl.asm. Everything on the screen goes through the BIOS's published calls.
;
;   PSET (x,y)[,c]      plot one pixel
;   PRESET (x,y)[,c]    = PSET whose default colour is BAKCLR (not FORCLR)
;   POINT(x,y)          function -> the pixel's colour (off-screen -> -1)
;
; Coordinates are int16. An off-screen coordinate (300, -1) is a silent no-op, not
; clipped; only a coordinate outside int16 raises (Overflow, ERR 6, inside
; get_int16_checked). SCREEN 0/1 -> Illegal function call (ERR 5). The
; last-referenced point (GRPACX/GRPACY) and the pending-target cells (GXPOS/GYPOS)
; move to the resolved (unclipped) coordinate on every PSET/PRESET, drawn or not, as
; on the VG-8020: PSET(10,20):PSET(300,100) leaves GRPAC = (300,100). Only the
; pixel plot is gated by the on-screen range test.
;
; Clean-room: own-design. PSET/PRESET/POINT + STEP semantics are the public
; MSX-BASIC language reference; the colour-clash rule, the clip/last-point behaviour
; and the tokens are black-box VG-8020 pins (spec §11.3/§11.4/§11.8/§11.9); the
; parser + marshalling are zerobas's own. No disassembly. See basic/PROVENANCE.md.

; --- ex_pset / ex_preset: the pixel-plot statements -------------------------
; Entry: HL on the PSET/PRESET token. The two differ only in the default colour
; used when `,c` is omitted (FORCLR vs BAKCLR).
    IF (BAKCLR - FORCLR) != (PRESET_TOKEN - PSET_TOKEN) || (high FORCLR) != (high BAKCLR)
                db      PSET_DEFAULT_COLOUR_LOOKUP_NEEDS_BAKCLR_AT_FORCLR_PLUS_TOKEN_DELTA
    ENDIF
                ; A = the statement token (exec_stmt's dispatch contract, asserted
                ; per token by tests/test_stmt_dispatch.py): PSET -> FORCLR, PRESET
                ; -> BAKCLR, the default colour
ex_pset:
ex_preset:
                ld      a,c
                add     a,low (FORCLR - PSET_TOKEN)
                ld      e,a
                ld      d,high FORCLR
                ld      a,(de)
    IF DEFINED MSX2_BASIC
                ld      ix,$006D
                call    gfx_bitmap
    ENDIF
                and     $0F
                push    af                  ; [the default colour]
                call    parse_coord         ; BC = x, DE = y (int16, STEP resolved); HL past ')'
                ; Work area := the point, THEN the SCREEN-2 gate: a bad coordinate
                ; expression must raise its own error before ERR 5, and a later
                ; colour fault must leave GRPAC on the point, as both references do
                ; (spec-basic-lineerr.md §2).
                call    gfx_mode_gate       ; BC/DE/HL preserved
                pop     af
                call    gfx_attr            ; the colour; BC/DE preserved
                jp      gr_dot

    IF DEFINED MSX2_BASIC
; --- gfx_bitmap: in SCREEN 5 and up the statement is C-BIOS's sub-ROM's, at IX --------
; In: HL = the text, A = what the entry gets. Below SCREEN 5 back, with both as they were.
gfx_bitmap:
                push    af
                ld      a,(SCRMOD)
                cp      5
                jr      nc,gfx_bitmap_sub
                pop     af
                ret
gfx_bitmap_sub:
                pop     af
                pop     de                  ; not back to the statement
                jp      exc_sub
    ENDIF

lg_or:          or      e
                ret

; --- relop_bit: A = token -> CF set & B = relation bit, else CF clear -------
; '<' -> 1 (less), '=' -> 2 (equal), '>' -> 4 (greater). --- relop_id: A = the token - GT_TOKEN, one of the three.
relop_bit:
                sub     GT_TOKEN
                cp      3
                ret     nc
relop_id:
                ld      b,a
                inc     b
                ld      a,8
rb_down:
                rrca
                djnz    rb_down
                ld      b,a
                scf
                ret

; --- cmp16_bits: signed compare HL(lhs) vs DE(rhs) -> A = 1/2/4 -------------
; 1 = lhs<rhs, 2 = equal, 4 = lhs>rhs. Clobbers A, HL, flags (DE preserved).
;
; Lives in basic/float-arith.asm (page-0 low region), so the page-0 float core can reach it
; while main-ROM page 1 is switched out; callers here resolve to it by label.

; file_line -- a line of the text in file 0 into LINEBUF, and into the program. A line that is too long goes on as another one. At the end
; the file is closed, and FILNAM's first byte says whether the program runs.
file_line:
                call    H_DSKC
                ld      hl,LINEBUF
fll_byte:
                push    hl
                call    arl_getbyte
                pop     hl
                jr      c,fll_end
                cp      $0A
                jr      z,fll_byte
                cp      $0D
                jr      z,fll_line
                ld      c,a
                ld      a,l
                cp      low (LINEBUF+LINEMAX)
                jr      nz,fll_put
                push    bc
                call    fll_store
                pop     bc
                ld      hl,LINEBUF
fll_put:
                ld      (hl),c
                inc     hl
                jr      fll_byte
fll_line:
                call    fll_store
                jp      repl_quiet
fll_end:
                ld      a,l
                cp      low LINEBUF
                jr      z,fll_close
                call    fll_store           ; the last line has no Return
                call    H_MAIN
fll_close:
                xor     a
                call    fch_do_close_ch
                call    scr_plain           ; no file is in use any more
                ld      hl,NLONLY           ; ,R: the clearing before the run leaves the other files open
                res     0,(hl)
                ld      a,(FILNAM)
                or      a
                jp      nz,run_prog
                jp      repl

; inp_question -- `? ` and the typed line. Out: HL = the comma in front of it, Z: nothing but blanks. Does not come back
; from Ctrl-C and Ctrl-STOP.
inp_question:
                call    inp_qinlin          ; basic/basicrom.asm
                push    hl
                rst     $10
                or      a
                pop     hl
                ret

; --- ex_wait: WAIT port,mask[,xor] -------------------------------------------
; Spin until `(INP(port) XOR xor) AND mask` is non-zero.
; `mask = 0` never terminates, on the reference too: that is the documented
; behaviour (WAIT blocks on a hardware line), not a bug to guard.
; Registers in the loop: D = mask, E = xor, C = port.
;   in:  HL -> the WAIT token (the stmt_table contract, as for ex_out)
ex_wait:
                call    eval_addr           ; DE = port (checked, as OUT's is)
                call    vdp_comma_byte      ; BC = the port, DE = the mask
                push    bc
                push    de                  ; the mask is not optional; both bytes 0..255: `WAIT 1,256` is
                                            ; error 5, `WAIT 256*256,1` error 6
                                            ; Evidence: evidence/t6enum_b9.out.
                ld      e,d                 ; E = the xor: 0 when it is left out
                dec     hl
                rst     $10
                jr      z,wt_go             ; two-argument form
                call    comma_byte       ; DE = xor, 0..255 (`WAIT 1,1,256` is 5)
wt_go:
                pop     bc
                ld      d,c                 ; D = the mask
                pop     bc                  ; C = the port number
wt_lp:
                in      a,(c)
                xor     e
                and     d
                ret     nz                  ; HL = the text behind, untouched since
                call    ckcntc              ; CTRL+STOP ends a wait that never comes true
                jr      wt_lp

; --- fn_hex / fn_oct / fn_bin: the radix-text family -------------
; HEX$(n) / OCT$(n) / BIN$(n) -> text of n viewed as an unsigned 16-bit value,
; base 16 / 8 / 2, no leading zeros, always >=1 digit (HEX$(0)="0",
; HEX$(-1)="FFFF"). One body, three entries: the only parameter is the mask of a
; digit's bits, kept across `eval` on the stack.
fn_hex:
                ld      c,$0F
                jr      fn_radix
fn_oct:
                ld      c,$07
                jr      fn_radix
fn_bin:
                ld      c,$01
fn_radix:                                   ; C = the mask
                push    bc
                call    fac_to_int_addr     ; DE = n: the address domain
                pop     bc
                ex      de,hl
                call    radix_text
                ex      de,hl
                jp      fn_text

; boot_run -- $4173's routine, where a disk ROM's hand-over jumps after its banner (page 1 = main, the line it
; wrote at BUF+10): the stack from STKTOP, then the hand-over line, RUN or RUN"AUTOEXEC.BAS, whose RUN calls
; H.STKE (MemMan's message lands there), and the prompt.
; Evidence: docs/archive/disk/disk-basic-hooks.md "The hand-over at boot", evidence/AE_zbnms_boot.out.
boot_run:
                ld      sp,(SAVSTK)
                call    autoexec_run        ; the hand-over's RUN"AUTOEXEC.BAS (cload.asm)
                jp      repl                ; read/eval loop (never returns)

; stop_trap -- is there a STOP trap to take CTRL-STOP or CTRL-C? NZ: yes, HL = its entry in the table. Z: no, a break: a typed line, STOP
; not ON (bit 0; it is set in the handler and after STOP STOP too), or ON without a handler. In this KEY(n) ON is different: it takes the key
; without a handler too (docs/concepts/interrupts-and-traps.md). Clobbers A.
; Evidence: evidence/AE_trapref3.out, evidence/trapref_probe.py@75c35e018.
stop_trap:
                call    is_direct
                ret     z
                ld      hl,ZTRAP+ZTI_STOP*ZTRAP_ENTSZ
                bit     0,(hl)
                ret     z
                inc     hl
                ld      a,(hl)              ; the handler's line
                inc     hl
                or      (hl)
                dec     hl
                dec     hl
                ret

; --- print_in_line: " in <HL>", or nothing if HL is $FFFF, a typed line; the prompt opens the new line ---
; in: HL = CURLIN (a break) or ERRLIN (an error). Clobbers A, BC, DE, HL.
print_in_line:
                ld      a,h
                and     l
                inc     a
                ret     z
pil_say:
                push    hl
                ld      hl,in_msg
                call    print_string        ; " in "
                pop     hl
                jp      ln_div_entry
print_in_hl:                                ; " in <HL>" + CRLF: RENUM's report
                call    pil_say
                jp      print_crlf

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
CIRCLE_PART     defl    2
                include "basic/circle.asm"
MCL_PART        defl    45
                include "basic/mcl.asm"
    ELSE
CIRCLE_PART     defl    10
                include "basic/circle.asm"
    ENDIF
; --- ex_line_gfx: LINE's drawing form. HL = behind the token. The drawing is basic/line.asm's. ---
ex_line_gfx:
    IF DEFINED MSX2_BASIC
                ld      ix,$0075
                call    gfx_bitmap
    ENDIF
                jp      gr_line

; PAINT [STEP](x,y)[,[colour][,border]]. HL = on the token.
ex_paint:
    IF DEFINED MSX2_BASIC
                ld      ix,$0069
                call    gfx_bitmap
    ENDIF
                call    coord_first
                call    gr_colour
                cp      ','
                jr      z,paint_border
                call    stmt_must_end
                ld      a,(ATRBYT)
                jp      paint_start
paint_border:
                rst     $10
                call    eval_byte_arg
                jp      paint_start

                include "basic/tapename.asm"
                include "basic/pubent-ptrget.inc"

; --- shared error tails -----------------------------------------------------
; err_illegal is an alias of interp.asm's err_illegal (basic/aliases-early.inc).
; Evidence: tools/dupspan_indep.py.

; fn_fpos -- FPOS(n), DE = n. Only a cartridge's file has an answer: a built-in device is Illegal function call, and
; a disk's file, a closed one and file 0 are Internal error, after the hook. Evidence: evidence/devcart_probe.py.
fn_fpos:
                add     a,a
                call    H_SAVD
                call    get_byte2
                ld      a,d
                or      e
                call    nz,fch_check        ; 5 / 52
                ld      a,e
                call    ms_blk              ; HL = the block, Z = closed
                jr      z,fps_hook
                ld      c,2                 ; ext_fn asks 18 - C
                call    ext_fn
fps_hook:
                ld      (DAC+2),de          ; the number in DAC, as LOF and LOC have it
                call    set_factyp2
                call    H_FPOS
                ld      a,51                ; Internal error
                jp      raise_error

; --- gfx_eval_colour: a colour, 0..15 (ERR 5 if outside) -> A. HL = the text, in and out. Clobbers BC, DE.
gfx_eval_colour:                            ; eval + strict int16 + 0..15 + GFX_C, the
                ; Evidence: docs/archive/spec-basic-graphics-g5.md §8.
                call    eval                ; three colour sites' pair
                call    get_int16_checked   ; DE = int16, ERR 6 -- two calls, not
                                            ; eval_int16_checked, so the depth under eval
                                            ; is unchanged
    IF DEFINED MSX2_BASIC
                xor     a                   ; a byte; SETATR refuses what the mode does not have
    ELSE
                ld      a,$F0               ; the 0..15 domain
    ENDIF
; --- gfx_chk_dom: the shared "is this int16 inside its domain?" leaf ---------
; (docs/spec-basic-paintbord.md.) in: DE = an already-eval'd +
; get_int16_checked'd value; A = the high-nibble mask that names the domain --
;
;     A = $F0  ->  0..15    (a colour nibble)
;     A = $00  ->  0..255   (a byte)
;
; out: A = E, the checked value. ERR 5 (Illegal function call) if outside.
;
; Every domain here is "the value fits in k low bits", so `mask AND e OR d` is zero
; exactly when it does; `or d` folds in the >255/negative half, because such an
; int16 has a non-zero high byte. One routine serves the colour rule (0..15) and
; PAINT's border rule (0..15 in MULTICOLOUR, 0..255 in SCREEN 2), which differ only
; in the mask.
; It does not set flags for the caller: A is the value on return, so a caller that
; wants to compare it must do so itself.
gfx_chk_dom:
                and     e
                or      d                   ; non-zero -> outside the domain
                jp      nz,err_illegal
                ld      a,e
                ret

; --- gfx_attr_fg / gfx_attr: the optional ",c" of PSET, PRESET, LINE, CIRCLE and PAINT ---
; In: HL = the cursor after the coordinates (CIRCLE: the radius); gfx_attr: A = the default colour, which is
; the foreground for gfx_attr_fg. Out: ATRBYT = the colour, HL at the next byte that is not a blank, A =
; that byte: a comma, the end, or leftover text after a given colour. BC and DE kept.
; ATRBYT is set as soon as the colour is known, so an error later in the statement leaves it. Text where a comma or
; the end should be is a Syntax error here, before anything is drawn and with ATRBYT as it was.
gfx_attr_fg:
                ld      a,(FORCLR)
    IF NOT DEFINED MSX2_BASIC
                and     $0F
    ENDIF
gfx_attr:
                push    bc
                push    de
                push    af                  ; [the default]
                call    skip_comma
                jr      z,ga_comma
                call    stmt_must_end
ga_default:
                pop     af
                jr      ga_set
ga_comma:
                call    req_operand         ; nothing after the comma: Missing operand
                cp      ','
                jr      z,ga_default
                pop     af
                call    gfx_eval_colour
ga_set:
    IF DEFINED MSX2_BASIC
                call    $011A               ; SETATR: ATRBYT
                jp      c,err_illegal
    ELSE
                ld      (ATRBYT),a
    ENDIF
                pop     de
                pop     bc
                ld      a,(hl)
                ret


; ===========================================================================
; G7 -- SPRITES: SPRITE$(n)= / SPRITE$(n) / PUT SPRITE / SPRITE ON|OFF|STOP
; docs/spec-basic-graphics-g7.md. The places in video memory come from the BIOS's CALPAT, CALATR and GSPSIZ.
;
; Every rule is a black-box measurement (evidence/g7_sprite_notes.md), never a
; disassembly.
; ===========================================================================
; --- err_syntax: a trappable Syntax error (ERR 2) ---
; Not `jp err_syntax`: that prints and aborts the RUN, so `ON ERROR GOTO` never sees
; it; the reference raises a trappable ERR 2 for every malformed sprite statement.
; err_syntax = err_syntax (play.asm); its equ is in basic/aliases-early.inc.


; --- ex_sprite: the statement forms that start with the SPRITE token ---
; `SPRITE$(n) = <string$>` (the pattern write) and `SPRITE ON|OFF|STOP`, which
; arm the sprite trap;
; all are legal in every mode, SCREEN 0 included. A bare `SPRITE` is ERR 2.
ex_sprite:
                cp      '$'                      ; the `$` is a character of its own
                jr      z,spr_assign
                call    tt_onoff            ; a bare SPRITE is a Syntax error
                ; SPRITE is a level sampled in each frame (sprtrap.asm): a collision already there when `SPRITE ON` runs is seen.
                ; `SPRITE STOP` does not remember one (docs/spec-traps-t4-sprite.md §1.3).
                ld      hl,ZTRAP+ZTI_SPRITE*ZTRAP_ENTSZ
                jp      trap_state_done

; --- SPRITE$(n) = <string$> ------------------------------------------------
; Writing needs a graphics mode (SCREEN 0 -> ERR 5) although reading does not.
; Short strings zero-pad, long ones truncate.
spr_assign:
                rst     $10
                ld      a,(SCRMOD)
                call    err_ill_0           ; SPRITE$= in SCREEN 0 -> ERR 5
                call    spr_index           ; DE = n; HL past ')'
                                            ; (SPRITE$(0)=5 -> ERR 13)
                push    de                  ; [n]
                rst     $08
                db      EQ_TOKEN
                call    str_eval            ; STRPTR -> [len][ptr]; `SPRITE$(0)=5` is ERR 13
                pop     de
                push    hl                  ; [the text]
                ld      a,e
                call    CALPAT              ; HL = its place in VRAM, A = its size
                ld      c,a
                ld      b,0
                push    bc                  ; [the size]
                push    hl                  ; [the place]
                xor     a
    IF DEFINED MSX2_BASIC
                call    $016B               ; BIGFIL: past the first 16K and in the active page
    ELSE
                call    FILVRM
    ENDIF
                pop     de
                pop     bc
                push    de
                call    fn_str
                pop     de
                ld      a,(hl)              ; the string's length: a longer one is cut
                or      a
                jr      z,spa_done
                cp      c
                jr      nc,spa_copy
                ld      c,a
spa_copy:
                call    pu_deref_body
                call    LDIRVM
spa_done:
                pop     hl
                ret

; --- ev_f_sprite: SPRITE$(n) as a string FACTOR -----------------------------
; Reached from ev_f_nonlet_far (basic/files.asm) with HL ON the SPRITE token. The
; result is EXACTLY the entry size -- never the length that was
; assigned (§3). Legal in every screen mode, SCREEN 0 included.
ev_f_sprite:
                rst     $10                 ; past the SPRITE token
                rst     $08
                db      '$'
                call    spr_index           ; DE = n; HL past ')'
                push    hl                  ; [the text]
                ld      a,e
                call    CALPAT              ; HL = its place in VRAM, A = its size
                push    hl
                call    str_temp_alloc      ; HL = temp descriptor, DE = body; A is kept
                pop     hl
                ld      c,a
                ld      b,0
                call    LDIRMV
                jp      sfi_done            ; pop hl, then str_is

; $5F5D, a variable's place without making it, for code outside BASIC: HL = the name. Out as ptr_get, and DE = 0: there is no such
; variable. An array it does make.
; Evidence: evidence/cartentry_probe.out.
                ds      $5F5D - $, $00
ms_ptrval:
                call    req_name_p
                jr      z,ptv_ary
                push    hl
                call    var_find_typed
                ex      de,hl
                pop     hl
                ret     c
                ld      de,0
                ret
ptv_ary:
                jp      ptg_ary

; --- ex_put_sprite: PUT SPRITE plane[,(x,y)|STEP(dx,dy)][,colour][,pattern] ---
; Reached from ex_put (basic/field.asm) with HL on the word SPRITE. Each part is in video memory before the next one is read, so an
; error in that leaves it there, as on the references (evidence/spritecalls_probe.out, evidence/spritereg_probe.out). The point is
; given modulo 256; GXPOS and GYPOS keep it whole.
ex_put_sprite:
                ld      a,(SCRMOD)
    IF DEFINED MSX2_BASIC
                ld      ix,$0151            ; SCREEN 4 and up: the sub-ROM's PUTSPRT
                cp      4
                jp      nc,exc_sub
    ENDIF
                inc     hl                  ; past the word SPRITE
                call    err_ill_0           ; SCREEN 0 has no sprites
                call    ms_getbyt           ; A = the plane
                cp      32
                jp      nc,err_illegal
                push    hl
                call    CALATR              ; its four bytes: y, x, pattern, colour
                inc     hl
                inc     hl
                inc     hl
                ex      (sp),hl             ; [the colour's place]
                rst     $08
                db      ','
                cp      ','
                jr      z,psp_colour        ; `PUT SPRITE 3,,7`: the place stays
                call    coord_first         ; BC = x, DE = y
                ex      (sp),hl
                dec     hl
                dec     hl
                dec     hl
                ld      a,e
                call    WRTVRM
                inc     hl
                ld      a,c
                rl      b                   ; left of the screen: 32 to the right, and bit 7 of the colour
                ld      bc,$007F
                jr      nc,psp_x
                add     a,32
                ld      b,$80
psp_x:
                call    WRTVRM
                inc     hl
                inc     hl
                call    psp_merge
                jr      nz,psp_done
psp_colour:
                rst     $10
                cp      ','
                jr      z,psp_pattern
                call    ms_getbyt           ; A = the colour
                cp      16
                jp      nc,err_illegal
                ld      b,a
                ld      c,$80
                ex      (sp),hl
                call    psp_merge
                jr      nz,psp_done
psp_pattern:
                rst     $10
                call    ms_getbyt           ; E = the pattern
                call    GSPSIZ
                ld      a,e
                jr      nc,psp_put
                cp      64
                jp      nc,err_illegal
                add     a,a                 ; 16 x 16: four patterns each
                add     a,a
psp_put:
                ex      (sp),hl
                dec     hl
                call    WRTVRM
                ex      (sp),hl
psp_done:
                pop     af
                ret                         ; anything left on the line is a Syntax error there

; --- spr_index: "(n)" -> DE = n, 0..255, else ERR 5; HL past ')' ------------
spr_index:
                call    g8_open_paren       ; DE = n, HL past ')' (same grammar as VDP(n)/BASE(n))
                ld      a,d
                or      a
                ret     z
                jp      err_illegal

; =============================================================================
; G8 -- VDP(n) / BASE(n): the VDP-register and table-base pseudo-arrays.
; docs/spec-basic-graphics-g8.md. The reads are work-area fetches (RG0SAV and BASETAB); the writes go through the BIOS's WRTVDP and
; its SETTXT, SETGRP and SETMLT (evidence/spritecalls_probe.out).

; --- ev_f_vdp / ev_f_base: the function forms (expr.asm dispatch) --
; One body for both: they differ only in the index limit and in whether the
; result is a byte from the register mirrors, an integer, or a word from the table, a single.
    IF DEFINED MSX2_BASIC
; The sub-ROM has both on MSX2: HL = the text on the function's word in, behind the ')' out; the value in DAC and VALTYP.
ev_f_vdp:
                ld      ix,$0165
                jr      g8_fn
ev_f_base:
                ld      ix,$016D
g8_fn:
                call    $015F               ; EXTROM
                push    hl
                jp      usr_ret             ; the value as USR's
    ELSE
ev_f_vdp:
                ld      a,8                 ; VDP(n): n in 0..8
                jr      g8_fn
ev_f_base:
                ld      a,19                ; BASE(n): n in 0..19
g8_fn:
                push    af                  ; [the highest n]
                rst     $10                 ; past the word
                call    spr_index           ; DE = n, HL past ')'
                pop     af
                cp      e
                jp      c,err_illegal
                push    hl                  ; [the text]
                cp      19
                ld      hl,RG0SAV           ; RG0SAV..+7 = register mirrors, +8 = STATFL (VDP(8))
                jr      nz,g8_fn_byte
                ex      de,hl
                add     hl,hl               ; BASE: the word at BASETAB + 2n
                ld      de,BASETAB
                add     hl,de
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
                jp      ev_uint_sng
g8_fn_byte:
                add     hl,de
                ld      e,(hl)
                ld      d,0
                pop     hl
                jp      set_factyp2
    ENDIF


; --- g8_open_paren: HL at "(<expr>)" -> DE = value, HL past the ')' --------
; Shared by the function forms above, the assignment forms below and
; spr_index (`SPRITE$(n)` and `VDP(n)` are the same grammar), so it is
; assembled when either G7 or G8 is built.
; close_paren = skip_spaces / cp ')' / jp nz,ERR 2 / inc hl; also called by pc_
; (graphics) and exp_pos_arg (print). raise_error resets SP, so raising one frame
; deeper is the same raise.
g8_open_paren:
                rst     $08
                db      '('
                call    eval_int16_checked      ; DE = n (ERR 13 on a string, ERR 6 > int16)
                rst     $08
                db      ')'
                ret


; --- ex_vdp_assign / ex_base_assign: the STATEMENT forms -------------------
; A statement whose first token is VDP/BASE is the assignment (spec §2), so these
; hang off interp.asm's dispatch rather than ex_let. `LET VDP(0)=2` is ERR 2 on the
; reference and falls out for free: ex_letkw only accepts a variable name.
    IF DEFINED MSX2_BASIC
ex_vdp_assign:
                ld      ix,$0161
                jr      g8_assign
ex_base_assign:
                ld      ix,$0169
                jr      g8_assign
ex_set:                                     ; an extension's SET first: it drops the word under H.SETS and does the statement
                call    H_SETS
                ld      ix,$0179
                jr      g8_assign
ex_vpoke:
                ld      ix,$0171
g8_assign:
                jp      exc_sub
    ELSE
; The number is refused before the value is read.
ex_vdp_assign:
                ld      b,8
                call    g8_number           ; [the register], HL on the value
                call    eval_byte_arg       ; not ms_getbyt: FRE(0) in it counts the stack
                pop     bc
                ld      c,b
                ld      b,a
                jp      WRTVDP              ; `VDP(7)=17,2` writes, then is a Syntax error

; BASE(n)=address, five a mode: names, colours, patterns, sprite attributes, sprite patterns. The address has to be one the table can
; be at. When the mode is on the screen, the VDP gets it at once.
ex_base_assign:
                ld      b,20
                call    g8_number
                call    eval                    ; not eval_int16_checked: FRE(0) in it counts the stack
                call    get_int16_checked       ; DE = the address
                pop     bc
                ld      c,b                 ; C = n
                push    hl                  ; [the text]
                push    de                  ; [the address]
                ld      b,0
                ld      hl,g8_steps
                add     hl,bc
                ex      de,hl
                add     hl,hl               ; H = the address / 64, L what is below that
                jp      c,err_illegal
                add     hl,hl
                jp      c,err_illegal          ; past the 16 KB
                ld      a,(de)
                and     h
                or      l
                jp      nz,err_illegal
                pop     de
                ld      hl,BASETAB
                add     hl,bc
                add     hl,bc
                ld      (hl),e
                inc     hl
                ld      (hl),d
                ld      a,c
                dec     b
bsa_mode:
                inc     b
                sub     5
                jr      nc,bsa_mode
                ld      a,(SCRMOD)
                cp      b
                call    z,g8_set_mode
                pop     hl
                ret
; SCREEN 1's table brings SCREEN 2's registers, and SCREEN 2's those of SCREEN 3: as the VG-8020 does it.
g8_set_mode:
                or      a
                jp      z,SETTXT
                dec     a
                jp      z,SETGRP
                jp      SETMLT
; the step of each address / 64, less 1
g8_steps:
                db      $0F,0,$1F,1,$1F, $0F,0,$1F,1,$1F, $0F,$7F,$7F,1,$1F, $0F,0,$1F,1,$1F

; "(n)=" behind the statement's word at HL, for n below B: n goes on the stack, as the high byte. HL is on the value.
g8_number:
                push    bc
                call    spr_index
                pop     bc
                ld      a,e
                cp      b
                jp      nc,err_illegal
                pop     bc
                push    af                  ; [n]
                push    bc
                rst     $08                 ; `VDP(0)` alone / `VDP(0),1`: Syntax error
                db      EQ_TOKEN
                jp      req_operand         ; `VDP(0)=`: Missing operand
    ENDIF
