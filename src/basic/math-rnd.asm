; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause

; =============================================================================
; math-rnd.asm -- RND(x). Current design: docs/mathpack.md §7; the bare § numbers
; below are docs/archive/spec-basic-mathpack-slice2.md's (§15).
; RND is a pseudo-random generator whose contract is sequence
; reproducibility, so the target is bit-for-bit identity with the reference
; (a program that reseeds with RND(-k) must read the same numbers), not a
; bounded-deviation envelope. That is achievable because the recurrence is
; exact integer arithmetic mod 1e14.
;
; Model (§15.1, characterized black-box on the VG-8020, 19 anchors plus a
; 20000-state sweep): state S is a 14-digit decimal integer in [0,1e14);
; advance(S) := (A*S + C) mod 1e14, A=21132486540519, C=14389820420821,
; S0=40649651372358 (the power-on/NEW/CLEAR/RUN seed, set by clear_vars in
; basic/vars.asm).
;   RND(x>0): S := advance(S), return S*1e-14 (the value of x is ignored).
;   RND(0):   return S*1e-14, no advance.
;   RND(x<0): S := advance(mant14), return S*1e-14, where mant14 is x's
;             14 digits read as a 14-digit integer (exponent and
;             sign ignored, hence RND(-1)=RND(-0.001)=RND(-1E9)).
; Always a double, no errors.
;
; The product is mul_digits' (basic/dacmath.asm), fp_mul's own digit multiply:
; all 28 digits, of which the low 14 are the product mod 1e14.
;
; RAM (§15.3). RND_SEED (basic/sysvars.inc) is the only persistent cell: the
; state must survive arbitrary statements between calls. It is RNDX+1
; ($F858..$F85E), inside the published RNDX cell: 14 digits, packed, MSD first.
; Clobbers A, B, C, D, E, H, L, ARG.
;
; PROVENANCE: A/C/S0 were recovered purely black-box (observing the VG-8020's
; RND output and fitting the LCG recurrence), admissible per §4.2, the same
; footing as the division characterization; no MSX ROM disassembly
; (PROVENANCE.md).
; =============================================================================

; --- fn_rnd: DAC (x) -> FAC (double, S*1e-14 in [0,1)) --------
fn_rnd:
                call    fn_math
                ld      a,(DAC)
                or      a
                jp      m,frnd_advance      ; RND(x<0): x's own digits are the state
                jr      z,frnd_output       ; RND(0): the current state again
                call    rnd_seed_fac
frnd_advance:
                ld      hl,RND_A
                call    ld_arg
                call    mul_digits
                ld      hl,RND_C+6          ; seed := the product's low half + C, mod 1e14
                ld      de,MP_ACC+13
                ld      b,7
                or      a
frnd_add:
                ld      a,(de)
                adc     a,(hl)
                daa
                ld      (de),a
                dec     de
                dec     hl
                djnz    frnd_add
                ld      hl,MP_ACC+7
                ld      de,RND_SEED
                ld      c,7                 ; B = 0 from the loop
                ldir
; --- frnd_output: RND_SEED -> FAC, normalised --------------------------------
frnd_output:
                call    rnd_seed_fac
                xor     a
                ld      (DAC+8),a           ; no guard digits
                jp      dad_norm

; rnd_seed_fac: FAC := the state * 1e-14 as a double, leading zeros and all.
; Clobbers A, BC, DE, HL.
rnd_seed_fac:
                ld      hl,RND_SEED
                ld      de,FAC
                ld      a,64
                ld      (de),a
                inc     de
move_7:
                ld      bc,7
                ldir
                ret

; The constants of advance(S), RND_A and RND_C, are in basic/str-engine.asm and basic/field.asm, where there was room.
