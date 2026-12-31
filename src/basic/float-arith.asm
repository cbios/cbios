; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; float-arith.asm -- the floating-point arithmetic core, included only inside
; basic/main.asm. It holds the binary operators (op_int, op_dbl, op_pow), the
; operands as doubles (op_right, dac_dbl, opd_dbl, dbl_int, int_bcd), the store coercions (fac_to_sng, fac_to_dbl),
; conversion of the FAC to integers (domain_convert_core, fac_to_int_*), signed integer
; \ and MOD (signed_div, signed_mod), the cmp16_bits leaf that
; must sit in the page-0 low region.
; The four operations themselves are basic/dacmath.asm. It also includes basic/biosfnk.asm.
; docs/concepts/numbers.md is the behavioural contract this file implements. No
; disassembly anywhere -- every algorithm below is own-design over the MSX2 TH
; BCD number format (basic/float.asm's header); the pinned values (rounding
; ties, overflow/underflow walls, conversion-domain boundaries, signed \/MOD
; results) come from probes/basic/basic_probe_float_arith.py (VG-8020),
; distilled into the spec.
;
; A number is worked on as it is stored: a lead byte (sign, decimal exponent + 64) and
; packed digits, 3 bytes of them for a single and 7 for a double. Every float operation
; is made in double precision: its operands go to DAC (FAC here) and ARG as doubles, and
; it leaves a double in DAC and FACTYP=8.
;
; Runtime errors (Overflow, Division by zero) are raised at once through raise_now
; (basic/str-engine.asm), which does not return.
; =============================================================================
; cmp16_bits (page-0 low region)
; =============================================================================
; Signed 16-bit compare HL(lhs) vs DE(rhs) -> A = 1 (lhs<rhs) / 2 (equal) /
; 4 (lhs>rhs). Leaf (no calls); clobbers A, HL, flags; DE preserved.
;
; Its answers are bcd_cmp's.
cmp16_bits:
                or      a
                sbc     hl,de               ; lhs - rhs; signed: less iff S xor V
                ld      a,2
                ret     z
                ld      a,h
                jp      po,c16_sign
                cpl
c16_sign:
                rla
rel_ne:                                     ; not equal: C-flag = less
                ld      a,1
                ret     c
                ld      a,4
                ret

; --- fp_cmp: DAC against ARG -> A = 1 (<) / 2 (=) / 4 (>), cmp16_bits' relation bits. DAC and
; ARG are kept. Clobbers B, C, DE, HL. --------------------------------------------
fp_cmp:
                ld      hl,DAC
                ld      de,ARG
                ld      a,(de)
                xor     (hl)
                ld      a,(hl)
                rla
                jp      m,rel_ne            ; the signs differ: the negative one is the smaller
                jr      nc,fcm_go
                ex      de,hl               ; both negative: the larger digits are the smaller
fcm_go:
                ld      b,8
                ld      a,(hl)
                or      a
                jr      nz,bcd_cmp
                ld      b,1                 ; a 0, whatever digits stand behind it
; --- bcd_cmp: HL -> A, DE -> B, both B bytes long, most significant first --
; -> A = 1 (A<B) / 2 (A==B) / 4 (A>B), as cmp16_bits. Clobbers A, B, C, HL, DE.
bcd_cmp:
                ld      a,(de)
                ld      c,a
                ld      a,(hl)
                cp      c
                jr      nz,rel_ne
                inc     hl
                inc     de
                djnz    bcd_cmp
                ld      a,2
                ret

; basic/biosfnk.asm: CALBAS, OUTDLP and other BIOS entries.
; Evidence: evidence/basicint_pop.out, tools/pin_plan.py.
                include "basic/biosfnk.asm"
; --- fac_is_dbl: every double result's end: FACTYP := 8. --- fac_is_typ: FACTYP := A.
; DE is no part of a real number: who wants an integer converts it (fac_to_int_strict,
; fac_to_int_addr, flt_to_int16). Tenants with page 1 switched out come here, so this stays
; in the low region. Clobbers A.
set_factyp2:                                ; the value in hand is an integer. Out: A = 2
                ld      a,2
                jr      fac_is_typ
; --- the zero-result tail: FAC+0..7 := 0, FACTYP := A := 8, DE := 0, B = 0, -
; HL = FAC+8, C untouched.
raf_zero_ok:
                ld      hl,FAC
                ld      b,8                 ; MKS$ and MKD$ show the digits, so they go too
                call    zero_fill
                ld      d,b
                ld      e,b
fac_is_dbl:
                ld      a,8
fac_is_typ:
                ld      (FACTYP),a
                ret

; --- domain_convert_core: the whole part of the number in DAC as an integer. C says which ones are allowed: 0 = the int16
; (\, MOD, AND, OR, XOR, NOT; -32769<x<32768), 1 = an address (POKE, VPOKE, HEX$, flt_to_int16; -32769<x<65536: one from
; 32768 on wraps, and a fraction takes it to the next).
; out: CF clear + DE = result, or CF set + DE = 0 (outside; the caller decides between
; an error and silence). Does not check FACTYP==2 (every caller does). Clobbers A, B, C, D, E, H, L.
domain_convert_core:
                ld      a,(FAC)
                and     $7F
                ld      de,0
                sub     64                  ; the digits in front of the point
                jr      z,dcc_none
                jr      c,dcc_none
                cp      6
                jr      nc,dcc_over
                ld      b,a
                ld      hl,FAC+1
dcc_digit:
                ld      a,c
                xor     $80                 ; bit 7: a byte's high digit
                ld      c,a
                ld      a,(hl)
                jp      m,dcc_high
                inc     hl
                jr      dcc_low
dcc_high:
                rrca
                rrca
                rrca
                rrca
dcc_low:
                and     $0F
                call    de_x10
                jr      c,dcc_over
                djnz    dcc_digit
                ld      a,(FAC)
                or      a
                jp      p,dcc_pos
                ld      hl,$8000            ; -32768 is the least in either domain
                sbc     hl,de               ; (CF = 0)
                jr      c,dcc_over
                call    neg_de
dcc_none:
                or      a
                ret
; --- eight bytes from HL to ARG, to DAC, to DE. In page 0: a disk ROM adds and multiplies with itself in page 1. ---
ld_arg:         ld      de,ARG
                jr      cpy8
ld_dac:         ld      de,DAC
cpy8:                                       ; (DE) := (HL), 8 bytes; HL and DE past them, BC = 0
                ld      bc,8
                ldir
                ret

; $3425 FOUT and $3426 PUFOUT, the math pack's: the number in DAC as text, as PRINT, and as PRINT USING with A, B and C for num_fmt.
; Evidence: evidence/cartentry_probe.py.
; --- ex_cont: CONT statement -- resume a STOPped / broken program ------------
; If a CONT resume point is live (recorded by cont_record at the last run stop,
; and not invalidated by RUN / NEW / CLEAR / a program edit), restore CURLIN and
; go on at OLDTXT. Otherwise report "Can't CONTINUE".
; Reached as a direct-mode statement from the REPL.
; CONT does not consume the resume point (docs/spec-basic-cont-record.md §2.1): a second bare CONT
; re-resumes the
; same point, and after a run that has finished that point is the $0000 end
; marker, so it resumes past the end, runs nothing and returns silently to Ok.
ex_cont:
                ld      hl,(OLDTXT)
                ld      a,h
                or      l
                jr      z,ex_cont_no        ; nothing to continue
                ; The control stack is as the run left it. go_stmt drops what is after CONT on the typed
                ; line, as the VG-8020 does.
                ld      de,(OLDLIN)
                ld      (CURLIN),de
                jp      go_stmt
ex_cont_no:
                ld      a,17                ; Can't CONTINUE, an ordinary error, typed or not
                jp      raise_error         ; (as the VG-8020). Evidence: evidence/contusr_run.out.

tap_wordout:                                ; the two bytes of HL
                ld      a,l
                call    tap_out
                ld      a,h
                jp      tap_out

                ds      $3425 - $, $00
                xor     a
                jp      pufout
dcc_over:
                ld      de,0
                scf
                ret
dcc_pos:
                ld      a,d
                or      a
                ret     p
                bit     0,c
                jr      z,dcc_over
                ld      a,(FACTYP)          ; five digits: HL = the byte the fraction starts in
                sub     3
                ld      b,a                 ; a single has 1 byte of it, a double 5
                ld      a,(hl)
                and     $0F
dcc_frac:
                jr      nz,dcc_up
                inc     hl
                ld      a,(hl)
                or      a
                djnz    dcc_frac
                ret
dcc_up:
                inc     de
                ret

; --- de_x10: DE := DE * 10 + A, A a digit. CF: past 65535, DE no number then. Keeps BC, HL.
de_x10:
                push    hl
                ld      h,d
                ld      l,e
                add     hl,hl
                jr      c,dx_over
                add     hl,hl
                jr      c,dx_over
                add     hl,de
                jr      c,dx_over
                add     hl,hl
                jr      c,dx_over
                ld      e,a
                ld      d,0
                add     hl,de
dx_over:
                ex      de,hl
                pop     hl
                ret

; --- fac_to_int_addr (POKE, VPOKE, HEX$ int arguments) / fac_to_int_strict (\, MOD, AND, OR,
; XOR, NOT operands): two entry points (C = 1 / 0) sharing one body. FACTYP=2 ->
; pass-through (DE unchanged); else domain_convert_core in the caller's domain, out of
; domain -> Overflow raised. FACTYP is 2 then. Clobbers A, B, C, D, E, H, L.
; An address, and what HEX$, OCT$ and BIN$ take, is rounded to six digits first when it is not negative: `POKE 49152.9999,1` writes
; at 49153, and `HEX$(9.99999999#)` is A. Evidence: probes/basic/answers/address_round.bas.
fac_to_int_addr:
    IF MODEL_MSX != MODEL_MSXTR
                rst     $28
                ret     m
                call    H_FRQI              ; on a turbo R it is MSX-MIDI's
    ENDIF
                rst     $28
                jr      c,fia_go            ; only a double has more digits
                ld      a,(FAC)
                or      a
                call    p,fac_to_sng
fia_go:
                ld      c,1
                jr      fac_to_int_go
fac_to_int_strict:
                ld      c,0
fac_to_int_go:
                call    num_only
                ret     m
fac_to_int_num:                             ; C = 0: DAC, a single or a double
                call    domain_convert_core
                jp      nc,set_factyp2
                jp      err_overflow        ; raised at once: the error sees the operand's own VALTYP

; --- eval_addr: eval, then fac_to_int_addr. HL = cursor in, advanced on return; DE = checked
; address-domain value. The argument parse shared by POKE and VPOKE (basic/poke.asm,
; basic/vdpio.asm). Clobbers as eval + fac_to_int_addr.
                                            ; (eval_addr is defined in basic/input.asm in the shipping build)

; =============================================================================
; Operands as doubles
; =============================================================================

; --- dac_dbl: DAC := the value in hand as a double. In: FACTYP, and DE the value of an
; integer (DAC holds a single or a double already). FACTYP is kept: a single's own four
; bytes stand as they are, so DAC is still that single too. Clobbers A, B, C, DE, HL.
dac_dbl:
                ld      hl,DAC
                rst     $28
                ret     nc
                jp      m,dbl_int
                jp      z,err_type
                jr      dbl_tail
; --- dbl_uint: the 8 bytes at HL := DE (0..65535) as a double, A its sign (0 / $80; a 0
; has none). Clobbers A, B, C, DE, HL.
dbl_uint:
                push    hl
                call    npk_uint
                pop     hl
                jr      dbl_tail

; --- op_right: ARG := a binary operator's right operand (FACTYP, and DE or DAC) as a double. In: C = the
; operator's id. Clobbers A, B, C, DE, HL.
op_right:
                ld      a,(FACTYP)
                cp      3
                jp      z,err_type
                ld      hl,DAC
                ld      bc,ARG
; --- opd_dbl: the 8 bytes at BC := a number as a double: A = its type, DE = an integer, HL -> a real one's bytes.
; Clobbers A, B, C, DE, HL.
opd_dbl:
                cp      2
                jr      nz,opd_float
                ld      h,b
                ld      l,c
; --- dbl_int: the 8 bytes at HL := DE (an int16) as a double. Clobbers A, B, C, DE, HL.
dbl_int:
                push    hl
                ex      de,hl
                call    int_bcd
                pop     hl
dbl_tail:                                   ; a single's last four bytes as a double
                ld      a,l
                add     a,4                 ; no operand crosses a page
                ld      l,a
                ld      b,4
; --- zero_fill: HL=ptr, B=count -> zero B bytes at (HL). HL NOT preserved --
; (ends just past the zeroed span).
; Clobbers A, B, HL.
zero_fill:
                xor     a
zf_lp:
                ld      (hl),a
                inc     hl
                djnz    zf_lp
                ret
opd_float:
                ld      d,b
                ld      e,c
                push    de
                call    cpy8
                pop     hl
                cp      8
                ret     z
                jr      dbl_tail

; --- fac_to_dbl: DAC := the value in hand as a double, FACTYP := 8.
fac_to_dbl:
                call    dac_dbl
                jp      fac_is_dbl
; --- int_signed: the end of `*` and `\`. DE = a magnitude 0..32768, A = its sign (0: positive),
; FACTYP 2. DE := the signed integer. --- int_pos: the same for a positive one (ABS). A positive 32768
; fits no integer: --- sng_32768 (DE = $8000) makes it the single 32768, as the VG-8020 and the CF-3300
; do for ABS, unary minus, `*` and `\`; their `+` and `-` give a double.
; --- uint_sng: DE = 0..65535 as a single, as FRE, TIME, ERL and BASE give it. uhl_sng: the same for HL.
; --- flt_ret_uint: DE = 0..65535 as a double.
; Evidence: evidence/int_edge_type.out.
int_signed:
                or      a
                jp      nz,neg_de
int_pos:
                ld      a,d
                xor     $80
                or      e
                ret     nz
sng_32768:
uint_sng:
                call    flt_ret_uint        ; its first four bytes are the single's
                jr      fac_is_sng
flt_ret_uint:
                ld      hl,DAC
                xor     a
                call    dbl_uint
                jp      fac_is_dbl
uhl_sng:
                ex      de,hl
                jr      uint_sng
; --- fac_to_sng: DAC := the value in hand as a single: rounded half up to 6 digits.
; --- dac_sng: the same for a double that DAC holds. FACTYP := 4.
; Past the range is Overflow. Clobbers A, B, C, DE, HL.
fac_to_sng:
                call    dac_dbl
dac_sng:
                call    sng_round
fac_is_sng:
                ld      a,4
                jp      fac_is_typ
; --- sng_round: the first four bytes of the double in DAC := it as a single.
sng_round:
                ld      a,(DAC+4)
                cp      $50
                ret     c
                ld      hl,DAC+3
                ld      b,3
                jp      bcd_up

; --- int_bcd: HL = an int16, DE -> a variable's value field -------------------
; Writes [lead][3 BCD pairs] -- what the packed form
; of the same exact value, single or double alike (an int16 has at most
; five digits; the caller clears a double's last four bytes).
; Clobbers A, BC, DE, HL.
int_bcd:
                push    de                  ; [dest]
                call    abs16               ; (32768 counts as 32768)
                push    af                  ; [dest][the sign]
npk_go:
                ld      de,0
                ld      bc,16*256+0         ; C, D, E = the packed digits so far
                ld      a,h
                or      a
                jr      nz,npk_skip
                ld      h,l                 ; below 256: its low byte alone
                ld      b,8
                or      h
                jr      z,npk_none
npk_skip:
                add     hl,hl
                jr      c,npk_add
                djnz    npk_skip            ; (never to its end: HL is not 0)
npk_bit:                                    ; the digits times 2, plus the next bit of HL
                add     hl,hl
npk_add:
                ld      a,e
                adc     a,a
                daa
                ld      e,a
                ld      a,d
                adc     a,a
                daa
                ld      d,a
                rl      c
                djnz    npk_bit
                ex      de,hl               ; C, H, L
                ld      b,$46               ; $40 + six digits: 0 d4 d3 d2 d1 d0
npk_first:                                  ; up until the first one is not 0
                ld      a,c
                or      a
                jr      nz,npk_half
                ld      c,h
                ld      h,l
                ld      l,a
                dec     b
                dec     b
                jr      npk_first
npk_half:
                cp      $10
                jr      nc,npk_lead
                dec     b
                ld      a,4
npk_up:
                add     hl,hl
                rl      c
                dec     a
                jr      nz,npk_up
npk_lead:
                pop     af                  ; A = the sign
                or      b                   ; the lead byte
                ex      de,hl
npk_put:
                pop     hl                  ; HL = dest
                ld      (hl),a
                inc     hl
                ld      (hl),c
                inc     hl
                ld      (hl),d
                inc     hl
                ld      (hl),e
                ret
npk_none:                                   ; the number 0: no sign, and four zero bytes
                pop     hl                  ; (A, C, D and E are 0)
                jr      npk_put
; npk_uint: the same for DE = 0..65535, A = the sign, HL -> the value field.
npk_uint:
                push    hl
                push    af
                ex      de,hl
                jr      npk_go

; =============================================================================
; LHS machine-stack frame + operand dispatch helpers
; =============================================================================

; =============================================================================
; abs16
; =============================================================================

; --- abs16: HL = signed int16 -> HL = |HL|, A = the original sign (0/$80). -
; Used by op_int's `*` for both operands. Clobbers A, DE.
abs16:
                ld      a,h
                and     $80
                ret     z
                ex      de,hl
; HL = -DE, P/V set for $8000 only. A stays.
neg_de_hl:
                ld      hl,0
                or      a
                sbc     hl,de
                ret

; --- mul16x16_32: HL(multiplicand, unsigned) * DE(multiplier, unsigned) ----
; -> 32-bit unsigned product in DE:HL (high:low). Classic shift-double-and-add
; over 16 iterations, MSB-first on the multiplier. The accumulator lives in
; DE:HL, the multiplier shifting out of DE's top as the product shifts in.
; Keeps BC; A = 0 on return.
mul16x16_32:
                push    bc                  ; C = the caller's sign: kept
                ld      b,h
                ld      c,l                 ; BC = multiplicand
                ld      hl,0                ; DE:HL = accumulator; DE = multiplier
                ld      a,16
m32_lp:
                add     hl,hl
                rl      e
                rl      d                   ; CF = the next multiplier bit
                jr      nc,m32_skip
                add     hl,bc
                jr      nc,m32_skip
                inc     de                  ; carry into the high word
m32_skip:
                dec     a
                jr      nz,m32_lp
                pop     bc
                ret

; DRAW and PLAY's parts here
    IF NOT DEFINED MSX2_BASIC
MCL_PART        defl    53
                include "basic/mcl.asm"
    ELSE
MCL_PART        defl    10
                include "basic/mcl.asm"
MCL_PART        defl    16
                include "basic/mcl.asm"
    ENDIF
opi_times:
                ; The magnitudes' full 32-bit product, against 32767 or, for a negative one, 32768.
                push    hl                  ; both, for a product past the integers
                push    de
                push    de
                call    abs16               ; HL = |left|, A = its sign (0 / $80)
                ld      c,a
                ex      (sp),hl
                call    abs16               ; HL = |right|, A = its sign
                xor     c
                ld      c,a                 ; C = the product's sign
                ex      de,hl
                pop     hl
                call    mul16x16_32         ; DE:HL = the product; C kept
                ld      a,d
                or      e
                jr      nz,opi_mulbig
                ex      de,hl
                ld      hl,32768
                sbc     hl,de               ; CF = 0
                jr      c,opi_mulbig
                pop     hl
                pop     hl
                ld      a,c
                jp      int_signed          ; the sign, and +32768 as a single
opi_mulbig:
                pop     de
                pop     hl
                ld      c,STAR_TOKEN-GT_TOKEN
opi_dbl:                                    ; two integers as doubles
                push    bc
                push    hl
                ld      hl,ARG
                call    dbl_int
                pop     de
                ld      hl,DAC
                call    dbl_int
                pop     bc

; --- op_dbl: DAC := DAC op ARG, two doubles, FACTYP := 8; a comparison gives -1 or 0 in DE under FACTYP 2.
; In: C as op_int; for `*` B = the left operand's type and FACTYP the right one's. Past the range is Overflow.
; Clobbers A, B, C, DE, HL.
op_dbl:
                ld      a,c
                sub     PLUS_TOKEN-GT_TOKEN
                jp      z,fp_add
                dec     a
                jr      z,fp_sub
                dec     a
                jr      z,opd_mul
                dec     a
                jr      z,opd_div
                dec     a
                jp      z,op_pow
                push    bc
                call    fp_cmp
                pop     bc
                ret
opd_div:
                ld      a,(ARG)
                or      a
                jp      nz,fp_div
                ld      a,11                ; a zero divisor is raised at once, with VALTYP 8,
                jp      raise_now8          ; as the VG-8020 does (evidence/deferr_side_run.out)
opd_mul:
                ; A zero product has exponent byte 0 and the digits of one operand: the left one's when either
                ; is a double, else the right one's (evidence/KOP_run1.out, KOP ZM).
                ld      hl,DAC
                ld      a,(ARG)
                or      a
                jr      z,opd_zero
                ld      a,(hl)
                or      a
                jp      nz,fp_mul
opd_zero:
                ld      a,(FACTYP)
                or      b
                and     8
                jr      nz,opd_zleft
                ld      hl,ARG
                call    ld_dac
opd_zleft:
                xor     a
                ld      (DAC),a
                jp      fac_is_dbl
; =============================================================================
; Signed \ and MOD
; =============================================================================

; --- signed_div: DE = dividend, HL = divisor, both int16 -> DE = the quotient, cut toward 0, HL = twice the remainder
; without a sign, FACTYP 2.
; -32768\-1 is +32768, which fits no int16: a single, no error (int_signed).
; --- signed_mod: the same -> DE = the remainder, with the dividend's sign, HL and FACTYP as signed_div's.
; Divisor 0: Division by zero. Clobber A, B, C, D, E, H, L.
signed_div:
                ld      a,h
                xor     d
                call    sdivmod
sdiv_end:
                add     hl,hl               ; for IDIV and IMOD, the published entries (basic/numtext.asm, basic/float.asm)
                jp      int_signed
signed_mod:
                ld      a,d
                call    sdivmod
                ld      e,l
                ld      d,h
                jr      sdiv_end
; sdivmod: DE, HL = the magnitudes of the quotient and the remainder; A = the sign in A's bit 7, as int_signed takes it.
sdivmod:
                and     $80
                push    af
                call    set_factyp2
                ld      a,h
                or      l
                jp      z,err_div0
                push    de
                call    abs16
                ld      b,h
                ld      c,l
                pop     hl
                call    abs16
                ex      de,hl
                call    udiv16
                pop     af
                ret

